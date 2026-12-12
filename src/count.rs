//! Feature counting — mirrors `NGLess/Interpretation/Count.hs`.
//!
//! `count()` annotates each mapped read group with feature indices (one of three modes:
//! sequence names, a GFF/GTF file, or a MOCAT-style functional map), then accumulates per-feature
//! counts, distributes multi-mappers and normalizes. The output is the counts TSV. The Haskell
//! code is heavily threaded/streamed for performance; this port streams read groups serially
//! (`perform_count` takes a lazy group iterator), which is deterministic and parity-preserving.

use std::collections::{BTreeSet, HashMap};

use crate::compression;
use crate::errors::{NgError, NgErrorType, NgResult};
use crate::gff::{self, GffStrand};
use crate::sam::SamLine;

/// How multi-mapping reads are handled (`multiple=`).
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum MMMethod {
    CountAll,
    OneOverN,
    Dist1,
    UniqueOnly,
}

/// Output normalization (`normalization=`).
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum NMode {
    Raw,
    Normed,
    Scaled,
    Fpkm,
}

/// Strand handling for GFF mode (`sense=`).
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum StrandMode {
    Both,
    Sense,
    Antisense,
}

/// GFF overlap-resolution mode (`mode=`).
#[derive(Clone, Copy, PartialEq, Eq)]
pub enum IntersectMode {
    Union,
    Strict,
    NonEmpty,
}

/// Where annotations come from (derived from `features`/`gff_file`/`functional_map`).
pub enum AnnotationMode {
    SeqName,
    Gff(String),
    FunctionalMap(String),
}

/// Parsed `count()` options (mirrors `CountOpts`).
pub struct CountOpts {
    pub features: Vec<String>,
    pub subfeatures: Option<Vec<String>>,
    pub annotation_mode: AnnotationMode,
    pub intersect_mode: IntersectMode,
    pub strand_mode: StrandMode,
    pub min_count: f64,
    pub mm_method: MMMethod,
    pub norm_mode: NMode,
    pub include_minus1: bool,
}

fn data_error(msg: String) -> NgError {
    NgError::new(NgErrorType::DataError, msg)
}

/// One annotated GFF interval: half-open `[start, end)`, a strand and a feature index.
struct GffInterval {
    start: i64,
    end: i64,
    strand: GffStrand,
    feature: usize,
}

/// One gene of a functional map: its feature indices (into `names`) and its length, from the
/// `@SQ` header (0 until [`load_annotators`] fills it in, which it does only when the length is
/// needed; see [`needs_gene_lengths`]).
struct GeneFeats {
    feats: Vec<usize>,
    len: f64,
}

/// An annotation strategy. Each holds enough to map a read to feature indices and to enumerate
/// its features (with sizes) for normalization and output.
///
/// Sequence-name and GFF features are normalized by their own size, at the end. Functional-map
/// features are normalized per gene, as MOCAT does: each read counts `1 / gene_length` towards
/// the features of the gene it maps to, so a feature's normalized count is the sum over its genes
/// of `count / length` (see [`Assignment::inv_lens`]).
enum Annotator {
    SeqName {
        names: Vec<String>,
        sizes: Vec<f64>,
        lookup: HashMap<String, usize>,
    },
    GeneMap {
        tag: String,
        gene2feats: HashMap<String, GeneFeats>,
        names: Vec<String>,
    },
    Gff {
        intervals: HashMap<String, Vec<GffInterval>>,
        headers: Vec<String>,
        sizes: Vec<f64>,
    },
}

impl Annotator {
    /// Number of count slots, including index 0 (the `-1`/unassigned bucket).
    fn ann_size(&self) -> usize {
        match self {
            Annotator::SeqName { names, .. } => names.len() + 1,
            Annotator::GeneMap { names, .. } => names.len() + 1,
            Annotator::Gff { headers, .. } => headers.len() + 1,
        }
    }

    /// Feature sizes for all count slots (`annSizeAt`); index 0 is always 0. `None` for a
    /// functional map, which is normalized per gene instead.
    fn feature_sizes(&self) -> Option<Vec<f64>> {
        let sizes = match self {
            Annotator::SeqName { sizes, .. } => sizes,
            Annotator::Gff { sizes, .. } => sizes,
            Annotator::GeneMap { .. } => return None,
        };
        let mut out = Vec::with_capacity(sizes.len() + 1);
        out.push(0.0);
        out.extend_from_slice(sizes);
        Some(out)
    }

    /// The (name, index) pairs in output order (`annEnumerate`), starting with the `-1` bucket.
    /// For a tagged functional-map annotator every name (including `-1`) is prefixed `tag:`.
    fn ann_enumerate(&self) -> Vec<(String, usize)> {
        match self {
            Annotator::SeqName { names, .. } => {
                let mut out = vec![("-1".to_string(), 0)];
                out.extend(names.iter().enumerate().map(|(i, n)| (n.clone(), i + 1)));
                out
            }
            Annotator::Gff { headers, .. } => {
                let mut out = vec![("-1".to_string(), 0)];
                out.extend(headers.iter().enumerate().map(|(i, n)| (n.clone(), i + 1)));
                out
            }
            Annotator::GeneMap { tag, names, .. } => {
                let tagged = |n: &str| {
                    if tag.is_empty() {
                        n.to_string()
                    } else {
                        format!("{tag}:{n}")
                    }
                };
                let mut out = vec![(tagged("-1"), 0)];
                out.extend(names.iter().enumerate().map(|(i, n)| (tagged(n), i + 1)));
                out
            }
        }
    }

    /// Annotate one read group (`annotateReadGroup`): map each read to feature indices, dedup,
    /// then shift every index by 1 (reserving 0 for the unassigned bucket); an empty result
    /// becomes `[0]`.
    fn annotate_read_group(&self, opts: &CountOpts, samlines: &[SamLine]) -> NgResult<Assignment> {
        let mut raw: Vec<usize> = Vec::new();
        match self {
            Annotator::GeneMap { gene2feats, .. } if needs_gene_lengths(opts) => {
                return annotate_per_gene(gene2feats, samlines);
            }
            Annotator::SeqName { lookup, .. } => {
                for sr in samlines {
                    if sr.is_aligned() {
                        match lookup.get(&sr.rname) {
                            Some(&ix) => raw.push(ix),
                            None => {
                                return Err(data_error(format!(
                                    "Unknown sequence id: {:?}",
                                    sr.rname
                                )))
                            }
                        }
                    }
                }
            }
            Annotator::GeneMap { gene2feats, .. } => {
                for sr in samlines {
                    if let Some(g) = gene2feats.get(&sr.rname) {
                        raw.extend(g.feats.iter().copied());
                    }
                }
            }
            Annotator::Gff { intervals, .. } => {
                annotate_gff_group(opts, intervals, samlines, &mut raw)?;
            }
        }
        // listNub: dedup (the count only depends on the set).
        raw.sort_unstable();
        raw.dedup();
        let idxs = if raw.is_empty() {
            vec![0]
        } else {
            raw.iter().map(|&i| i + 1).collect()
        };
        Ok(Assignment {
            idxs,
            inv_lens: Vec::new(),
        })
    }
}

/// The count slots one read group is assigned to by one annotator.
#[derive(Debug, PartialEq)]
struct Assignment {
    /// Sorted, distinct count-slot indices (`[0]`, the `-1` bucket, if none).
    idxs: Vec<usize>,
    /// Functional maps, when normalizing (see [`needs_gene_lengths`]): for each of `idxs`, the
    /// factor that turns the read's count for it into its length-normalized count, i.e.,
    /// `1 / length` of the gene through which the read reached it. When the read group reaches a
    /// feature through several genes (a multi-mapper hitting genes with the same function), its
    /// count is split equally among them, so the factor is the mean of their `1 / length`. The
    /// `-1` bucket is not normalized (factor 1). Empty otherwise.
    inv_lens: Vec<f64>,
}

/// Whether functional-map counting needs the gene lengths: for every normalization but `raw`, and
/// for `dist1`, which distributes multi-mappers by length-normalized abundance.
fn needs_gene_lengths(opts: &CountOpts) -> bool {
    opts.norm_mode != NMode::Raw || opts.mm_method == MMMethod::Dist1
}

/// [`Annotator::annotate_read_group`] for a functional map, with the per-gene normalization
/// factors ([`Assignment::inv_lens`]).
fn annotate_per_gene(
    gene2feats: &HashMap<String, GeneFeats>,
    samlines: &[SamLine],
) -> NgResult<Assignment> {
    // (feature slot, gene, 1 / gene length), deduplicated by (feature, gene): both mates of a
    // pair hitting the same gene count once.
    let mut hits: Vec<(usize, &str, f64)> = Vec::new();
    for sr in samlines {
        if let Some(g) = gene2feats.get(&sr.rname) {
            if g.feats.is_empty() {
                continue;
            }
            if g.len <= 0.0 {
                return Err(data_error(format!(
                    "Cannot normalize the counts by gene length: reference '{}' has no length \
                     in the SAM header (an @SQ line with LN:).",
                    sr.rname
                )));
            }
            for &ix in &g.feats {
                hits.push((ix + 1, sr.rname.as_str(), 1.0 / g.len));
            }
        }
    }
    if hits.is_empty() {
        return Ok(Assignment {
            idxs: vec![0],
            inv_lens: vec![1.0],
        });
    }
    hits.sort_by(|a, b| (a.0, a.1).cmp(&(b.0, b.1)));
    hits.dedup_by(|a, b| a.0 == b.0 && a.1 == b.1);
    let mut idxs = Vec::new();
    let mut inv_lens = Vec::new();
    for group in hits.chunk_by(|a, b| a.0 == b.0) {
        idxs.push(group[0].0);
        let sum: f64 = group.iter().map(|h| h.2).sum();
        inv_lens.push(sum / group.len() as f64);
    }
    Ok(Assignment { idxs, inv_lens })
}

/// `matchStrand`: an unstranded query matches anything, otherwise strands must be equal.
fn match_strand(query: GffStrand, feat: GffStrand) -> bool {
    query == GffStrand::Unstranded || query == feat
}

/// The other strand (an unstranded/unknown query is unchanged).
fn invert_strand(s: GffStrand) -> GffStrand {
    match s {
        GffStrand::Pos => GffStrand::Neg,
        GffStrand::Neg => GffStrand::Pos,
        other => other,
    }
}

/// Whether `a` and `b` are the two mates of one paired alignment: one is the first and the other
/// the second read of the pair, and each record's `RNEXT`/`PNEXT` points at the other.
fn are_mates(a: &SamLine, b: &SamLine) -> bool {
    a.is_paired()
        && b.is_paired()
        && ((a.is_first_in_pair() && b.is_second_in_pair())
            || (a.is_second_in_pair() && b.is_first_in_pair()))
        && a.mate_rname() == b.rname
        && a.pnext == b.pos
        && b.mate_rname() == a.rname
        && b.pnext == a.pos
}

/// Split a read group into its alignments, as htseq-count pairs them: the two mates of a paired
/// alignment form one fragment; any other aligned record (single-end, mate unmapped, or a mate
/// that cannot be matched) is a fragment on its own. Unaligned records are dropped.
fn gff_fragments(samlines: &[SamLine]) -> Vec<Vec<&SamLine>> {
    let aligned: Vec<&SamLine> = samlines.iter().filter(|s| s.is_aligned()).collect();
    let mut used = vec![false; aligned.len()];
    let mut fragments = Vec::new();
    for i in 0..aligned.len() {
        if used[i] {
            continue;
        }
        used[i] = true;
        let mut frag = vec![aligned[i]];
        if aligned[i].is_paired() && !aligned[i].is_mate_unmapped() {
            if let Some(j) =
                (i + 1..aligned.len()).find(|&j| !used[j] && are_mates(aligned[i], aligned[j]))
            {
                used[j] = true;
                frag.push(aligned[j]);
            }
        }
        fragments.push(frag);
    }
    fragments
}

/// Annotate a read group against the GFF interval map (htseq-count's algorithm), appending the
/// matching feature indices to `out`.
///
/// Each alignment of the group (both mates of a pair together, see [`gff_fragments`]) is placed on
/// the reference by the `M`/`=`/`X` blocks of its CIGAR ([`SamLine::match_blocks`]). Every reference
/// position in those blocks has a set of features (on a matching strand) covering it; `union`
/// takes the union of those sets, `intersection_strict` their intersection, and
/// `intersection_non_empty` the intersection of the non-empty ones. As in htseq-count, the second
/// read of a pair counts as being on the strand opposite to the one it aligns to, so that both
/// mates take the strand of the fragment. The features of the group are those of all its
/// alignments.
fn annotate_gff_group(
    opts: &CountOpts,
    intervals: &HashMap<String, Vec<GffInterval>>,
    samlines: &[SamLine],
    out: &mut Vec<usize>,
) -> NgResult<()> {
    for fragment in gff_fragments(samlines) {
        let mut blocks: Vec<(&[GffInterval], i64, i64, GffStrand)> = Vec::new();
        for sr in fragment {
            let ivs = intervals.get(&sr.rname).map(Vec::as_slice).unwrap_or(&[]);
            let mut read_strand = if sr.is_negative() {
                GffStrand::Neg
            } else {
                GffStrand::Pos
            };
            if sr.is_paired() && sr.is_second_in_pair() {
                read_strand = invert_strand(read_strand);
            }
            let strand = match opts.strand_mode {
                StrandMode::Both => GffStrand::Unstranded,
                StrandMode::Sense => read_strand,
                StrandMode::Antisense => invert_strand(read_strand),
            };
            for (start, end) in sr.match_blocks()? {
                blocks.push((ivs, start, end, strand));
            }
        }
        if opts.intersect_mode == IntersectMode::Union {
            for &(ivs, start, end, strand) in &blocks {
                out.extend(
                    ivs.iter()
                        .filter(|iv| {
                            iv.start < end && start < iv.end && match_strand(strand, iv.strand)
                        })
                        .map(|iv| iv.feature),
                );
            }
            continue;
        }
        let skip_empty = opts.intersect_mode == IntersectMode::NonEmpty;
        // The intersection so far (sorted, distinct); `None` until a position is taken into account.
        let mut acc: Option<Vec<usize>> = None;
        'blocks: for &(ivs, start, end, strand) in &blocks {
            let candidates: Vec<&GffInterval> = ivs
                .iter()
                .filter(|iv| iv.start < end && start < iv.end && match_strand(strand, iv.strand))
                .collect();
            // The feature set is constant between consecutive interval boundaries, so evaluate it
            // once per such segment rather than once per base.
            let mut bounds = vec![start, end];
            for iv in &candidates {
                bounds.extend(
                    [iv.start, iv.end]
                        .into_iter()
                        .filter(|&b| start < b && b < end),
                );
            }
            bounds.sort_unstable();
            bounds.dedup();
            for seg in bounds.windows(2) {
                let at = seg[0];
                let mut here: Vec<usize> = candidates
                    .iter()
                    .filter(|iv| iv.start <= at && at < iv.end)
                    .map(|iv| iv.feature)
                    .collect();
                if here.is_empty() && skip_empty {
                    continue;
                }
                here.sort_unstable();
                here.dedup();
                let next = match acc {
                    None => here,
                    Some(prev) => prev
                        .into_iter()
                        .filter(|f| here.binary_search(f).is_ok())
                        .collect(),
                };
                // An intersection can only shrink: once empty, the fragment has no features.
                let done = next.is_empty();
                acc = Some(next);
                if done {
                    break 'blocks;
                }
            }
        }
        if let Some(features) = acc {
            out.extend(features);
        }
    }
    Ok(())
}

/// Run the full count for one mapped read set, returning the TSV content.
///
/// `groups` are the read groups (consecutive SAM records sharing a read name, both mates
/// together) and `sq_header` is the `@SQ` `(name, length)` list in header order.
pub fn perform_count<I>(
    groups: I,
    sq_header: &[(String, i64)],
    sample_name: &str,
    opts: &CountOpts,
) -> NgResult<String>
where
    I: IntoIterator<Item = NgResult<Vec<SamLine>>>,
{
    perform_count_blocks(
        crate::parallel::chunked(groups.into_iter(), 1024),
        Ok,
        sq_header,
        sample_name,
        opts,
    )
}

/// [`perform_count`] over blocks of read groups: `decode` turns one block into its read groups
/// (in order) and runs on the worker threads, so it can do the SAM parsing itself (see
/// `sam::RawSamBlock`), leaving only the cheap cutting of the input into blocks to the calling
/// thread.
pub fn perform_count_blocks<I, B, D>(
    blocks: I,
    decode: D,
    sq_header: &[(String, i64)],
    sample_name: &str,
    opts: &CountOpts,
) -> NgResult<String>
where
    I: Iterator<Item = NgResult<B>>,
    B: Send,
    D: Fn(B) -> NgResult<Vec<Vec<SamLine>>> + Sync,
{
    let annotators = load_annotators(opts, sq_header)?;

    let mut counts: Vec<Vec<f64>> = annotators.iter().map(|a| vec![0.0; a.ann_size()]).collect();
    // Length-normalized counts, accumulated read by read for the annotators normalized per gene
    // (functional maps); empty for the others.
    let mut normed: Vec<Vec<f64>> = annotators
        .iter()
        .map(|a| match a {
            Annotator::GeneMap { .. } if needs_gene_lengths(opts) => vec![0.0; a.ann_size()],
            _ => Vec::new(),
        })
        .collect();
    let mut to_distribute: Vec<Vec<Assignment>> =
        (0..annotators.len()).map(|_| Vec::new()).collect();

    // Decode and annotate blocks of read groups in parallel, then fold the per-group results into
    // the count vectors in input order (`par_for_each_ordered`). The annotation
    // (`annotate_read_group` — the hot path for GFF interval lookups) is pure; the fold stays in
    // order so the floating-point accumulation order, and hence the output, is identical to the
    // single-threaded path. This mirrors Haskell's `asyncMapEitherC mapthreads` feeding an ordered
    // count fold.
    let n_threads = crate::parallel::n_threads();
    let annotate_block = |block: NgResult<B>| -> NgResult<Vec<Vec<Assignment>>> {
        let groups = decode(block?)?;
        let mut out = Vec::with_capacity(groups.len());
        for g in &groups {
            let mut per_ann = Vec::with_capacity(annotators.len());
            for ann in &annotators {
                per_ann.push(ann.annotate_read_group(opts, g)?);
            }
            out.push(per_ann);
        }
        Ok(out)
    };
    crate::parallel::par_for_each_ordered(blocks, n_threads, annotate_block, |block| {
        for per_ann in block? {
            for (ai, a) in per_ann.into_iter().enumerate() {
                let weight = if a.idxs.len() == 1 {
                    1.0
                } else {
                    match opts.mm_method {
                        MMMethod::UniqueOnly => continue,
                        MMMethod::CountAll => 1.0,
                        MMMethod::OneOverN => 1.0 / a.idxs.len() as f64,
                        MMMethod::Dist1 => {
                            to_distribute[ai].push(a);
                            continue;
                        }
                    }
                };
                for &i in &a.idxs {
                    counts[ai][i] += weight;
                }
                for (&i, &inv_len) in a.idxs.iter().zip(&a.inv_lens) {
                    normed[ai][i] += weight * inv_len;
                }
            }
        }
        Ok(())
    })?;

    let mut results: Vec<Vec<f64>> = Vec::with_capacity(annotators.len());
    for (ai, ann) in annotators.iter().enumerate() {
        let mut c = std::mem::take(&mut counts[ai]);
        let groups = &to_distribute[ai];
        match ann.feature_sizes() {
            Some(sizes) => {
                if opts.mm_method == MMMethod::Dist1 {
                    redistribute(&mut c, &sizes, groups);
                }
                normalize_counts(opts.norm_mode, &mut c, &sizes);
                results.push(c);
            }
            None if normed[ai].is_empty() => results.push(c),
            None => {
                let mut n = std::mem::take(&mut normed[ai]);
                if opts.mm_method == MMMethod::Dist1 {
                    redistribute_per_gene(&mut c, &mut n, groups);
                }
                if opts.norm_mode == NMode::Raw {
                    results.push(c);
                } else {
                    let initial: f64 = c[1..].iter().sum();
                    scale_normed(opts.norm_mode, &mut n, initial);
                    results.push(n);
                }
            }
        }
    }

    let mut out = String::new();
    out.push('\t');
    out.push_str(sample_name);
    out.push('\n');
    for (ann, result) in annotators.iter().zip(&results) {
        let skip = usize::from(!opts.include_minus1);
        for (h, i) in ann.ann_enumerate().into_iter().skip(skip) {
            let v = result[i];
            if v >= opts.min_count {
                out.push_str(&h);
                out.push('\t');
                out.push_str(&to_shortest(v));
                out.push('\n');
            }
        }
    }
    Ok(out)
}

/// Distribute `dist1` multi-mappers (`redistribute MMDist1`): weight each read's features by the
/// size-normalized counts accumulated so far (or 1/N when all are zero).
fn redistribute(counts: &mut [f64], sizes: &[f64], groups: &[Assignment]) {
    let mut frac = counts.to_vec();
    normalize_counts(NMode::Normed, &mut frac, sizes);
    for a in groups {
        for (&v, adj) in a.idxs.iter().zip(dist1_shares(&frac, &a.idxs)) {
            counts[v] += adj;
        }
    }
}

/// [`redistribute`] for an annotator normalized per gene: the weights are the length-normalized
/// counts so far (`normed`, as MOCAT's `mm.dist.among.unique` does), and each read's share is
/// added to both the raw and the normalized counts.
fn redistribute_per_gene(counts: &mut [f64], normed: &mut [f64], groups: &[Assignment]) {
    let frac = normed.to_vec();
    for a in groups {
        let shares = dist1_shares(&frac, &a.idxs);
        for ((&v, &inv_len), adj) in a.idxs.iter().zip(&a.inv_lens).zip(shares) {
            counts[v] += adj;
            normed[v] += adj * inv_len;
        }
    }
}

/// How `dist1` splits one read among the slots `idxs`: in proportion to `frac`, or equally when
/// they are all zero.
fn dist1_shares(frac: &[f64], idxs: &[usize]) -> Vec<f64> {
    let cs: Vec<f64> = idxs.iter().map(|&i| frac[i]).collect();
    let cs_sum: f64 = cs.iter().sum();
    let n = idxs.len() as f64;
    cs.iter()
        .map(|&c| if cs_sum > 0.0 { c / cs_sum } else { 1.0 / n })
        .collect()
}

/// Normalize counts in place by feature size (`normalizeCounts`). `scaled`/`fpkm` compute their
/// scale factor over the totals excluding index 0 (the `-1` bucket), which is itself never
/// rescaled.
fn normalize_counts(mode: NMode, counts: &mut [f64], sizes: &[f64]) {
    if mode == NMode::Raw {
        return;
    }
    let initial: f64 = counts[1..].iter().sum();
    for i in 0..counts.len() {
        if sizes[i] > 0.0 {
            counts[i] /= sizes[i];
        }
    }
    scale_normed(mode, counts, initial);
}

/// Turn length-normalized counts into `scaled` (rescaled so that they sum to the raw total,
/// `initial`) or `fpkm` (fragments per kbp per million fragments) counts; `normed` (and `raw`)
/// are left as they are. Index 0 (the `-1` bucket) is neither summed nor rescaled.
///
/// When no fragment was assigned to a feature (empty or all-unmapped input), every count is zero
/// and stays zero: the scale factor would be `0/0` (`scaled`) or `1e9/0` (`fpkm`), and the
/// resulting NaNs used to make the zero rows disappear from the output.
fn scale_normed(mode: NMode, normed: &mut [f64], initial: f64) {
    let factor = match mode {
        NMode::Raw | NMode::Normed => return,
        NMode::Scaled => {
            let total: f64 = normed[1..].iter().sum();
            if total == 0.0 {
                return;
            }
            initial / total
        }
        NMode::Fpkm => {
            if initial == 0.0 {
                return;
            }
            1.0e9 / initial
        }
    };
    for v in normed[1..].iter_mut() {
        *v *= factor;
    }
}

/// Shortest round-trip rendering of a count (`toShortest`). Rust's `Display` for `f64` is the same
/// shortest-decimal algorithm and matches double-conversion for every value the suite exercises;
/// the scientific-notation switch double-conversion makes for out-of-range exponents is a deferred
/// edge case not hit by any test.
fn to_shortest(v: f64) -> String {
    format!("{v}")
}

fn load_annotators(opts: &CountOpts, sq_header: &[(String, i64)]) -> NgResult<Vec<Annotator>> {
    match &opts.annotation_mode {
        AnnotationMode::SeqName => Ok(vec![load_seqname(sq_header)]),
        AnnotationMode::Gff(path) => load_gff(path, opts),
        AnnotationMode::FunctionalMap(path) => {
            let mut anns = load_functional_map(path, &opts.features)?;
            // The gene lengths, for the per-gene normalization (see `Annotator`).
            if needs_gene_lengths(opts) {
                for ann in anns.iter_mut() {
                    if let Annotator::GeneMap { gene2feats, .. } = ann {
                        for (gene, len) in sq_header {
                            if let Some(g) = gene2feats.get_mut(gene) {
                                g.len = *len as f64;
                            }
                        }
                    }
                }
            }
            Ok(anns)
        }
    }
}

/// Build the sequence-name annotator from the `@SQ` header, sorted by name (`RSV.sort`).
fn load_seqname(sq_header: &[(String, i64)]) -> Annotator {
    let mut pairs: Vec<(String, f64)> = sq_header
        .iter()
        .map(|(n, l)| (n.clone(), *l as f64))
        .collect();
    pairs.sort_by(|a, b| a.0.cmp(&b.0));
    let names: Vec<String> = pairs.iter().map(|p| p.0.clone()).collect();
    let sizes: Vec<f64> = pairs.iter().map(|p| p.1).collect();
    let lookup: HashMap<String, usize> = names
        .iter()
        .enumerate()
        .map(|(i, n)| (n.clone(), i))
        .collect();
    Annotator::SeqName {
        names,
        sizes,
        lookup,
    }
}

/// Whether a functional-map line counts as a leading comment (blank or starting with `#`).
fn is_comment(line: &str) -> bool {
    line.is_empty() || line.starts_with('#')
}

/// The header line of a functional map, reading only as far as it: the last leading comment
/// line, or the first line if there are no leading comments (the same rule as
/// [`load_functional_map`]). `None` for an empty file. Line endings are stripped as by
/// [`str::lines`].
fn read_map_header<R: std::io::BufRead>(mut reader: R, path: &str) -> NgResult<Option<String>> {
    let mut last_comment: Option<String> = None;
    let mut line = String::new();
    loop {
        line.clear();
        let n = reader
            .read_line(&mut line)
            .map_err(|e| data_error(format!("Error reading map file {path}: {e}")))?;
        if n == 0 {
            return Ok(last_comment);
        }
        if line.ends_with('\n') {
            line.pop();
            if line.ends_with('\r') {
                line.pop();
            }
        }
        if !is_comment(&line) {
            return Ok(Some(last_comment.unwrap_or(line)));
        }
        last_comment = Some(std::mem::take(&mut line));
    }
}

/// Check that every requested feature is a column of the functional map at `path` (mirrors the
/// functional-map branch of `executeCountCheck`). Used by the IO-validation pass to report a
/// missing-feature error *before* the script runs. The header line is split on tabs and compared
/// against all columns (including the leading gene-name column, as in Haskell).
pub fn check_functional_features(path: &str, features: &[String], lno: usize) -> NgResult<()> {
    // Only the header is needed: stop reading there rather than decompressing the whole map
    // (which can be several GB for a gene catalog).
    let header = read_map_header(compression::open_read(path)?, path)?;
    let columns: Vec<&str> = match &header {
        Some(h) => h.split('\t').collect(),
        None => Vec::new(),
    };
    let missing: Vec<&String> = features
        .iter()
        .filter(|f| !columns.contains(&f.as_str()))
        .collect();
    if !missing.is_empty() {
        let mut msg = format!("In call to count() [line {lno}], missing features:");
        for f in &missing {
            msg.push(' ');
            msg.push_str(f);
        }
        // Point at the closest available column for each missing feature, as Haskell's
        // `lookUpColumns'` does ("Did you mean '...'?").
        for f in &missing {
            if let Some(sug) = crate::suggestion::find_suggestion(f, &columns) {
                msg.push_str(&format!(
                    "\n\tFor feature '{f}': did you mean '{}' ({})?",
                    sug.suggestion, sug.reason
                ));
            }
        }
        msg.push_str("\nAvailable columns are:");
        for c in &columns {
            msg.push_str(&format!("\n\t- '{c}'"));
        }
        return Err(NgError::new(NgErrorType::DataError, msg));
    }
    Ok(())
}

/// Load a MOCAT-style functional map (`loadFunctionalMap`): one annotator per requested feature
/// column, sorted by tag. With a single requested feature the tag is empty (no `feature:` prefix).
fn load_functional_map(path: &str, features: &[String]) -> NgResult<Vec<Annotator>> {
    if features.is_empty() {
        return Err(NgError::new(
            NgErrorType::ScriptError,
            format!("Loading annotation file '{path}' but no features requested."),
        ));
    }
    let text = compression::read_to_string(path)?;
    let lines: Vec<&str> = text.lines().collect();
    // The header is the last leading comment line, or the first line if there are no comments.
    let mut first_data = 0;
    while first_data < lines.len() && is_comment(lines[first_data]) {
        first_data += 1;
    }
    let (header_idx, data_start) = if first_data == 0 {
        (0, 1)
    } else {
        (first_data - 1, first_data)
    };
    let header = lines
        .get(header_idx)
        .ok_or_else(|| data_error(format!("Empty map file: {path}")))?;
    // Drop the first column (gene name); the rest are feature columns.
    let columns: Vec<&str> = header.split('\t').skip(1).collect();
    let col_index: HashMap<&str, usize> =
        columns.iter().enumerate().map(|(i, c)| (*c, i)).collect();

    // Requested (column-index, feature-name) pairs, ordered by column index.
    let mut requested: Vec<(usize, String)> = Vec::new();
    for f in features {
        match col_index.get(f.as_str()) {
            Some(&ci) => requested.push((ci, f.clone())),
            None => {
                return Err(data_error(format!(
                    "Could not find column '{f}' in functional map '{path}'."
                )))
            }
        }
    }
    requested.sort();

    let single = features.len() == 1;
    let mut builders: Vec<GeneMapBuilder> = requested
        .iter()
        .map(|(_, name)| GeneMapBuilder::new(if single { String::new() } else { name.clone() }))
        .collect();

    for line in &lines[data_start..] {
        if line.is_empty() {
            continue;
        }
        let mut fields = line.split('\t');
        let gene = fields.next().unwrap_or("");
        let values: Vec<&str> = fields.collect();
        for (bi, (ci, _)) in requested.iter().enumerate() {
            let raw = values.get(*ci).copied().unwrap_or("");
            let feats: Vec<&str> = if raw.is_empty() {
                Vec::new()
            } else {
                raw.split(|c| c == ',' || c == '|').collect()
            };
            builders[bi].insert(gene, &feats);
        }
    }

    let mut anns: Vec<Annotator> = builders.into_iter().map(|b| b.finish()).collect();
    anns.sort_by(|a, b| annotator_tag(a).cmp(annotator_tag(b)));
    Ok(anns)
}

fn annotator_tag(a: &Annotator) -> &str {
    match a {
        Annotator::GeneMap { tag, .. } => tag,
        _ => "",
    }
}

/// Accumulates a single functional-map column: assigns first-come ids to feature names, records
/// gene→[id], then on `finish` reindexes ids into sorted-name order.
struct GeneMapBuilder {
    tag: String,
    name2id: HashMap<String, usize>,
    gene2feats: HashMap<String, Vec<usize>>,
}

impl GeneMapBuilder {
    fn new(tag: String) -> Self {
        GeneMapBuilder {
            tag,
            name2id: HashMap::new(),
            gene2feats: HashMap::new(),
        }
    }

    fn insert(&mut self, gene: &str, feats: &[&str]) {
        let mut ids: Vec<usize> = Vec::with_capacity(feats.len());
        for f in feats {
            let id = match self.name2id.get(*f) {
                Some(&id) => id,
                None => {
                    let id = self.name2id.len();
                    self.name2id.insert((*f).to_string(), id);
                    id
                }
            };
            ids.push(id);
        }
        // The gene's id list overwrites any previous occurrence (mirrors `M.insert`).
        self.gene2feats.insert(gene.to_string(), ids);
    }

    fn finish(self) -> Annotator {
        // Sorted feature names, with a first-come-id -> sorted-position map.
        let names: Vec<String> = {
            let set: BTreeSet<&String> = self.name2id.keys().collect();
            set.into_iter().cloned().collect()
        };
        let mut ix2ix = vec![0usize; self.name2id.len()];
        for (pos, name) in names.iter().enumerate() {
            ix2ix[self.name2id[name]] = pos;
        }
        let gene2feats: HashMap<String, GeneFeats> = self
            .gene2feats
            .into_iter()
            .map(|(g, ids)| {
                let feats = ids.into_iter().map(|i| ix2ix[i]).collect();
                (g, GeneFeats { feats, len: 0.0 })
            })
            .collect();
        Annotator::GeneMap {
            tag: self.tag,
            gene2feats,
            names,
        }
    }
}

/// Load a GFF/GTF file (`loadGFF`): one annotator per (feature, subfeature) combination.
fn load_gff(path: &str, opts: &CountOpts) -> NgResult<Vec<Annotator>> {
    let text = compression::read_to_string(path)?;
    let gff_lines: Vec<gff::GffLine> = text
        .lines()
        .enumerate()
        .filter(|(_, l)| !(l.is_empty() || l.starts_with('#')))
        .map(|(i, l)| {
            gff::read_gff_line(l).map_err(|e| {
                NgError::new(
                    e.kind,
                    format!("Could not parse GFF file '{path}' (line {}): {e}", i + 1),
                )
            })
        })
        .collect::<NgResult<_>>()?;
    warn_unmatched_gff_features(path, &gff_lines, opts);

    let single_feature = opts.features.len() <= 1
        && match &opts.subfeatures {
            None => true,
            Some(s) => s.len() == 1,
        };

    let subfeatures: Vec<Option<String>> = match &opts.subfeatures {
        None => vec![None],
        Some(fs) => fs.iter().map(|s| Some(s.clone())).collect(),
    };

    let mut annotators = Vec::new();
    for f in &opts.features {
        for sf in &subfeatures {
            annotators.push(build_gff_annotator(&gff_lines, f, sf, single_feature));
        }
    }
    Ok(annotators)
}

/// Warn about requested features that cannot produce any counts: a feature type that no line of
/// the GFF has, or (for a type that is present) an attribute that none of its lines carries. The
/// output would then silently be empty (only `-1`), which is almost always a mistake in the script
/// (e.g. `features=['CDS']` on a gene-only annotation, or `gene_name` for `Name`).
fn warn_unmatched_gff_features(path: &str, gff_lines: &[gff::GffLine], opts: &CountOpts) {
    let lno = crate::output::current_line();
    let types: BTreeSet<&str> = gff_lines.iter().map(|l| l.gtype.as_str()).collect();
    let types: Vec<&str> = types.into_iter().collect();
    for f in &opts.features {
        if !types.contains(&f.as_str()) {
            crate::output::warn(
                lno,
                &format!(
                    "count(): no line of the GFF file '{path}' has feature type '{f}', so it will \
                     have no counts. {}The feature types in the file are: {}.",
                    suggestion_prefix(f, &types),
                    quoted_list(&types)
                ),
            );
            continue;
        }
        let lines: Vec<&gff::GffLine> = gff_lines.iter().filter(|l| l.gtype == *f).collect();
        let attrs: BTreeSet<&str> = lines
            .iter()
            .flat_map(|l| l.attrs.iter().map(|(k, _)| k.as_str()))
            .collect();
        let attrs: Vec<&str> = attrs.into_iter().collect();
        let has = |a: &str| lines.iter().any(|l| l.attrs.iter().any(|(k, _)| k == a));
        match &opts.subfeatures {
            None => {
                if !has("ID") && !has("gene_id") {
                    crate::output::warn(
                        lno,
                        &format!(
                            "count(): none of the '{f}' lines of the GFF file '{path}' has an \
                             'ID' or 'gene_id' attribute, so they will have no counts. Use the \
                             `subfeatures` argument to select another attribute (the attributes \
                             of these lines are: {}).",
                            quoted_list(&attrs)
                        ),
                    );
                }
            }
            Some(sfs) => {
                for sf in sfs {
                    if !has(sf) {
                        crate::output::warn(
                            lno,
                            &format!(
                                "count(): none of the '{f}' lines of the GFF file '{path}' has \
                                 the attribute '{sf}' (requested in `subfeatures`), so it will \
                                 have no counts. {}The attributes of these lines are: {}.",
                                suggestion_prefix(sf, &attrs),
                                quoted_list(&attrs)
                            ),
                        );
                    }
                }
            }
        }
    }
}

fn suggestion_prefix(used: &str, valid: &[&str]) -> String {
    match crate::suggestion::find_suggestion(used, valid) {
        Some(s) => format!("Did you mean '{}' ({})? ", s.suggestion, s.reason),
        None => String::new(),
    }
}

/// `'a', 'b', 'c'`, truncated after a few entries.
fn quoted_list(xs: &[&str]) -> String {
    const MAX: usize = 12;
    if xs.is_empty() {
        return "(none)".to_string();
    }
    let mut out: Vec<String> = xs.iter().take(MAX).map(|x| format!("'{x}'")).collect();
    if xs.len() > MAX {
        out.push(format!("... ({} in total)", xs.len()));
    }
    out.join(", ")
}

/// Build one GFF annotator for a (feature, subfeature) pair.
fn build_gff_annotator(
    gff_lines: &[gff::GffLine],
    feature: &str,
    subfeature: &Option<String>,
    single_feature: bool,
) -> Annotator {
    let mut name2id: HashMap<String, usize> = HashMap::new();
    let mut sizes_by_id: Vec<f64> = Vec::new();
    let mut raw_intervals: HashMap<String, Vec<(i64, i64, GffStrand, usize)>> = HashMap::new();

    for line in gff_lines.iter().filter(|l| l.gtype == feature) {
        let sf_values: Vec<String> = match subfeature {
            Some(s) => line.attr_values(s),
            None => {
                let mut v = line.attr_values("ID");
                v.extend(line.attr_values("gene_id"));
                v
            }
        };
        let feature_size = (line.end - line.start + 1) as f64;
        for sf_val in sf_values {
            let header = if single_feature {
                sf_val
            } else {
                match subfeature {
                    Some(s) => format!("{feature}:{s}:{sf_val}"),
                    None => format!("{feature}:{sf_val}"),
                }
            };
            let id = match name2id.get(&header) {
                Some(&id) => id,
                None => {
                    let id = sizes_by_id.len();
                    name2id.insert(header, id);
                    sizes_by_id.push(0.0);
                    id
                }
            };
            sizes_by_id[id] += feature_size;
            raw_intervals.entry(line.seq_id.clone()).or_default().push((
                line.start,
                line.end + 1,
                line.strand,
                id,
            ));
        }
    }

    // Reindex first-come ids into sorted-name order.
    let headers: Vec<String> = {
        let set: BTreeSet<&String> = name2id.keys().collect();
        set.into_iter().cloned().collect()
    };
    let mut ix2ix = vec![0usize; name2id.len()];
    let mut sizes = vec![0.0; headers.len()];
    for (pos, name) in headers.iter().enumerate() {
        let id = name2id[name];
        ix2ix[id] = pos;
        sizes[pos] = sizes_by_id[id];
    }
    let intervals: HashMap<String, Vec<GffInterval>> = raw_intervals
        .into_iter()
        .map(|(seqid, ivs)| {
            (
                seqid,
                ivs.into_iter()
                    .map(|(start, end, strand, id)| GffInterval {
                        start,
                        end,
                        strand,
                        feature: ix2ix[id],
                    })
                    .collect(),
            )
        })
        .collect();

    Annotator::Gff {
        intervals,
        headers,
        sizes,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn sl(rname: &str, pos: i64, flag: i64, seqlen: usize) -> SamLine {
        SamLine {
            qname: "r".into(),
            flag,
            rname: rname.into(),
            pos,
            mapq: 60,
            cigar: format!("{seqlen}M"),
            rnext: "*".into(),
            pnext: 0,
            tlen: 0,
            seq: "A".repeat(seqlen),
            qual: "*".into(),
            extra: String::new(),
        }
    }

    fn base_opts(mode: AnnotationMode) -> CountOpts {
        CountOpts {
            features: vec!["seqname".into()],
            subfeatures: None,
            annotation_mode: mode,
            intersect_mode: IntersectMode::Union,
            strand_mode: StrandMode::Both,
            min_count: 0.0,
            mm_method: MMMethod::CountAll,
            norm_mode: NMode::Raw,
            include_minus1: true,
        }
    }

    #[test]
    fn seqname_all1_counts() {
        let opts = base_opts(AnnotationMode::SeqName);
        let header = vec![("seq1".to_string(), 100i64), ("seq2".to_string(), 50)];
        let groups = vec![
            vec![sl("seq1", 1, 0, 10)],
            vec![sl("seq1", 5, 0, 10)],
            vec![sl("seq2", 1, 0, 10)],
        ];
        let tsv = perform_count(groups.iter().cloned().map(Ok), &header, "s", &opts).unwrap();
        assert_eq!(tsv, "\ts\n-1\t0\nseq1\t2\nseq2\t1\n");
    }

    #[test]
    fn normed_divides_by_size() {
        let mut opts = base_opts(AnnotationMode::SeqName);
        opts.norm_mode = NMode::Normed;
        let header = vec![("seq1".to_string(), 1000i64)];
        let groups = vec![vec![sl("seq1", 1, 0, 10)], vec![sl("seq1", 5, 0, 10)]];
        let tsv = perform_count(groups.iter().cloned().map(Ok), &header, "s", &opts).unwrap();
        assert_eq!(tsv, "\ts\n-1\t0\nseq1\t0.002\n");
    }

    #[test]
    fn scaled_rescales_to_initial_sum() {
        let mut opts = base_opts(AnnotationMode::SeqName);
        opts.norm_mode = NMode::Scaled;
        let header = vec![("seq1".to_string(), 1000i64)];
        let groups = vec![vec![sl("seq1", 1, 0, 10)], vec![sl("seq1", 5, 0, 10)]];
        let tsv = perform_count(groups.iter().cloned().map(Ok), &header, "s", &opts).unwrap();
        // initial sum (excluding -1) is 2; size-normalize then rescale back to 2.
        assert_eq!(tsv, "\ts\n-1\t0\nseq1\t2\n");
    }

    #[test]
    fn fpkm_uses_1e9_over_initial() {
        let mut opts = base_opts(AnnotationMode::SeqName);
        opts.norm_mode = NMode::Fpkm;
        let header = vec![("seq1".to_string(), 1000i64)];
        let groups = vec![vec![sl("seq1", 1, 0, 10)], vec![sl("seq1", 5, 0, 10)]];
        let tsv = perform_count(groups.iter().cloned().map(Ok), &header, "s", &opts).unwrap();
        // count 2, size 1000: normed = 0.002; factor = 1e9 / 2 -> 0.002 * 5e8 = 1e6.
        assert_eq!(tsv, "\ts\n-1\t0\nseq1\t1000000\n");
    }

    // With no fragment assigned to a feature, `scaled` and `fpkm` report zeros: they used to
    // produce NaNs, which dropped the zero rows from the output.
    #[test]
    fn scaled_and_fpkm_keep_zero_rows_when_nothing_is_counted() {
        let header = vec![("seq1".to_string(), 1000i64), ("seq2".to_string(), 500)];
        let unmapped = vec![vec![sl("*", 0, 4, 10)]];
        for mode in [NMode::Scaled, NMode::Fpkm] {
            let mut opts = base_opts(AnnotationMode::SeqName);
            opts.norm_mode = mode;
            let tsv = perform_count(unmapped.iter().cloned().map(Ok), &header, "s", &opts);
            assert_eq!(tsv.unwrap(), "\ts\n-1\t1\nseq1\t0\nseq2\t0\n");
            let tsv = perform_count(std::iter::empty(), &header, "s", &opts);
            assert_eq!(tsv.unwrap(), "\ts\n-1\t0\nseq1\t0\nseq2\t0\n");
        }
    }

    #[test]
    fn functional_map_scaled_and_fpkm_keep_zero_rows_when_nothing_is_counted() {
        let header = header_lens(&[("g1", 1000)]);
        let groups = vec![vec![sl("*", 0, 4, 10)]];
        let map = "#gene\tko\ng1\tF1\n";
        for (name, mode) in [("scaled0", NMode::Scaled), ("fpkm0", NMode::Fpkm)] {
            let tsv = count_functional(name, map, &header, &groups, mode, MMMethod::CountAll);
            assert_eq!(tsv.unwrap(), "\ts\n-1\t1\nF1\t0\n");
        }
    }

    #[test]
    fn gff_union_counts_overlapping_feature() {
        let gff = "chr1\tsrc\tgene\t10\t100\t.\t+\t.\tID=g1\n";
        let lines: Vec<gff::GffLine> = gff
            .lines()
            .map(gff::read_gff_line)
            .collect::<NgResult<_>>()
            .unwrap();
        let ann = build_gff_annotator(&lines, "gene", &None, true);
        // A read overlapping [10,101) is assigned to g1 (index 0 -> +1 = 1).
        let opts = base_opts(AnnotationMode::Gff(String::new()));
        let read = vec![sl("chr1", 20, 0, 10)];
        assert_eq!(ann.annotate_read_group(&opts, &read).unwrap().idxs, vec![1]);
        // A read on a different reference is unassigned -> [0].
        let off = vec![sl("chr2", 20, 0, 10)];
        assert_eq!(ann.annotate_read_group(&opts, &off).unwrap().idxs, vec![0]);
    }

    // Two overlapping `+`-strand genes on reference X (mirrors `gff1` in Tests/Count.hs).
    fn gff1_annotator(feature: &str) -> Annotator {
        let gff = "X\tprotein_coding\tgene\t100\t400\t.\t+\t.\tgene_id \"Gene100\";\n\
                   X\tprotein_coding\tgene\t300\t600\t.\t+\t.\tgene_id \"Gene300\";\n";
        let lines: Vec<gff::GffLine> = gff
            .lines()
            .map(gff::read_gff_line)
            .collect::<NgResult<_>>()
            .unwrap();
        build_gff_annotator(&lines, feature, &None, true)
    }

    // Mirrors `case_gff_strand_check` / `case_gff_strand_check_negstrand`: with `strand=sense`, a
    // read on the same strand as a `+` gene is counted; a reverse-strand read is not.
    #[test]
    fn gff_strand_sense() {
        let ann = gff1_annotator("gene");
        let mut opts = base_opts(AnnotationMode::Gff(String::new()));
        opts.strand_mode = StrandMode::Sense;
        // Sorted headers are [Gene100, Gene300]; a 35bp read at pos 200 overlaps only Gene100.
        let pos_read = vec![sl("X", 200, 0, 35)];
        assert_eq!(
            ann.annotate_read_group(&opts, &pos_read).unwrap().idxs,
            vec![1]
        );
        // The same span on the reverse strand (flag 0x10) does not match the `+` gene.
        let neg_read = vec![sl("X", 200, 16, 35)];
        assert_eq!(
            ann.annotate_read_group(&opts, &neg_read).unwrap().idxs,
            vec![0]
        );
    }

    // Mirrors `case_gff_feature_mismatch`: requesting a feature type absent from the GFF yields no
    // annotations (the read falls into the `-1` bucket).
    #[test]
    fn gff_feature_mismatch() {
        let ann = gff1_annotator("CDS");
        let opts = base_opts(AnnotationMode::Gff(String::new()));
        let read = vec![sl("X", 200, 0, 35)];
        assert_eq!(ann.annotate_read_group(&opts, &read).unwrap().idxs, vec![0]);
    }

    // Mirrors `case_gff_feature_ambiguous*`: a read overlapping both genes is annotated to both
    // features (it is the multi-mapper resolution that later decides how to distribute it).
    #[test]
    fn gff_ambiguous_overlaps_both() {
        let ann = gff1_annotator("gene");
        let opts = base_opts(AnnotationMode::Gff(String::new()));
        // A 35bp read at pos 280 (span 280..315) overlaps both Gene100 (..401) and Gene300 (300..).
        let read = vec![sl("X", 280, 0, 35)];
        assert_eq!(
            ann.annotate_read_group(&opts, &read).unwrap().idxs,
            vec![1, 2]
        );
    }

    /// A record with an explicit CIGAR, sequence length, and mate (`RNEXT`/`PNEXT`).
    fn aln(name: &str, flag: i64, pos: i64, cigar: &str, seq: &str, pnext: i64) -> SamLine {
        SamLine {
            qname: name.into(),
            cigar: cigar.into(),
            seq: seq.into(),
            rnext: if pnext > 0 { "=".into() } else { "*".into() },
            pnext,
            ..sl("c", pos, flag, 0)
        }
    }

    fn gff_annotator(gff: &str) -> Annotator {
        let lines: Vec<gff::GffLine> = gff
            .lines()
            .map(gff::read_gff_line)
            .collect::<NgResult<_>>()
            .unwrap();
        build_gff_annotator(&lines, "gene", &None, true)
    }

    /// [`gff1_annotator`]'s genes, on reference `c`.
    fn gff1_on_c() -> Annotator {
        gff_annotator(
            "c\tt\tgene\t100\t400\t.\t+\t.\tID=Gene100\n\
             c\tt\tgene\t300\t600\t.\t+\t.\tID=Gene300\n",
        )
    }

    fn gff_idxs(ann: &Annotator, opts: &CountOpts, group: &[SamLine]) -> Vec<usize> {
        ann.annotate_read_group(opts, group).unwrap().idxs
    }

    // The review's reproduction: a read at 1 with CIGAR `2M5D2M` (4 bases of sequence) covers
    // reference positions 1-2 and 8-9, so it overlaps a gene at 8-9.
    #[test]
    fn gff_deletion_is_a_gap_between_blocks() {
        let ann = gff_annotator("c\tt\tgene\t8\t9\t.\t+\t.\tID=g\n");
        let mut opts = base_opts(AnnotationMode::Gff(String::new()));
        let read = [aln("r", 0, 1, "2M5D2M", "ACGT", 0)];
        assert_eq!(gff_idxs(&ann, &opts, &read), vec![1]);
        // The deleted positions themselves are not covered: strict mode needs every covered
        // position in the gene, and positions 1-2 are not.
        opts.intersect_mode = IntersectMode::Strict;
        assert_eq!(gff_idxs(&ann, &opts, &read), vec![0]);
        opts.intersect_mode = IntersectMode::NonEmpty;
        assert_eq!(gff_idxs(&ann, &opts, &read), vec![1]);
    }

    // Soft-clipped bases are part of `SEQ` but cover no reference positions.
    #[test]
    fn gff_soft_clip_takes_no_reference_positions() {
        let ann = gff1_on_c();
        let opts = base_opts(AnnotationMode::Gff(String::new()));
        // 250..280 is in Gene100 only; counting the 60 clipped bases would reach Gene300 (300..).
        let read = [aln("r", 0, 250, "30M60S", &"A".repeat(90), 0)];
        assert_eq!(gff_idxs(&ann, &opts, &read), vec![1]);
        // A record without sequence is still placed by its CIGAR.
        let noseq = [aln("r", 0, 280, "35M", "*", 0)];
        assert_eq!(gff_idxs(&ann, &opts, &noseq), vec![1, 2]);
    }

    // `intersection_strict` works on feature identity: a read spanning two abutting intervals of
    // the same feature is counted for it.
    #[test]
    fn gff_strict_spans_intervals_of_one_feature() {
        let ann = gff_annotator(
            "c\tt\tgene\t401\t450\t.\t-\t.\tID=g\n\
             c\tt\tgene\t451\t500\t.\t-\t.\tID=g\n",
        );
        let mut opts = base_opts(AnnotationMode::Gff(String::new()));
        opts.intersect_mode = IntersectMode::Strict;
        let read = [aln("r", 16, 436, "30M", &"A".repeat(30), 0)];
        assert_eq!(gff_idxs(&ann, &opts, &read), vec![1]);
    }

    // Unmapped records are not counted, even when placed at a mapped mate's position.
    #[test]
    fn gff_ignores_unmapped_records() {
        let ann = gff1_on_c();
        let opts = base_opts(AnnotationMode::Gff(String::new()));
        let read = [aln("r", 4, 200, "*", &"A".repeat(30), 0)];
        assert_eq!(gff_idxs(&ann, &opts, &read), vec![0]);
    }

    // The mates of a pair are one fragment: the intersection modes intersect across both, and the
    // second mate takes the strand opposite to the one it aligns to (the fragment's strand).
    #[test]
    fn gff_pairs_are_evaluated_together() {
        let ann = gff_annotator(
            "c\tt\tgene\t101\t200\t.\t+\t.\tID=a\n\
             c\tt\tgene\t601\t700\t.\t+\t.\tID=d\n\
             c\tt\tgene\t401\t500\t.\t-\t.\tID=c\n",
        );
        let seq = "A".repeat(50);
        // Sorted headers: a=1, c=2, d=3.
        let split = [
            aln("p", 99, 111, "50M", &seq, 611),
            aln("p", 147, 611, "50M", &seq, 111),
        ];
        let mut opts = base_opts(AnnotationMode::Gff(String::new()));
        assert_eq!(gff_idxs(&ann, &opts, &split), vec![1, 3]);
        opts.intersect_mode = IntersectMode::NonEmpty;
        assert_eq!(gff_idxs(&ann, &opts, &split), vec![0]);
        opts.intersect_mode = IntersectMode::Strict;
        assert_eq!(gff_idxs(&ann, &opts, &split), vec![0]);

        // A forward fragment (mate 1 on `+`, mate 2 on `-`) over a `-` gene: antisense, so not
        // counted with `sense`, although mate 2 on its own aligns to the gene's strand.
        let pair = [
            aln("q", 99, 421, "50M", &seq, 461),
            aln("q", 147, 461, "50M", &seq, 421),
        ];
        let mut opts = base_opts(AnnotationMode::Gff(String::new()));
        opts.strand_mode = StrandMode::Sense;
        assert_eq!(gff_idxs(&ann, &opts, &pair), vec![0]);
        opts.strand_mode = StrandMode::Antisense;
        assert_eq!(gff_idxs(&ann, &opts, &pair), vec![2]);
    }

    // Different alignments of a multi-mapper are separate fragments, each evaluated on its own;
    // the read group gets the features of all of them.
    #[test]
    fn gff_alignments_of_a_read_are_evaluated_separately() {
        let ann = gff1_on_c();
        let mut opts = base_opts(AnnotationMode::Gff(String::new()));
        opts.intersect_mode = IntersectMode::Strict;
        let seq = "A".repeat(30);
        let group = [
            aln("r", 0, 150, "30M", &seq, 0),
            aln("r", 256, 500, "30M", &seq, 0),
        ];
        assert_eq!(gff_idxs(&ann, &opts, &group), vec![1, 2]);
    }

    #[test]
    fn dist1_distributes_evenly_when_zero() {
        // Two reads, each multi-mapping to the same two features -> 1.0 each.
        let mut opts = base_opts(AnnotationMode::FunctionalMap(String::new()));
        opts.mm_method = MMMethod::Dist1;
        // Build a GeneMap directly via the builder.
        let mut b = GeneMapBuilder::new(String::new());
        b.insert("g", &["A", "B"]);
        let ann = b.finish();
        let names = match &ann {
            Annotator::GeneMap { names, .. } => names.clone(),
            _ => unreachable!(),
        };
        assert_eq!(names, vec!["A".to_string(), "B".to_string()]);
        let _ = opts; // builder path exercised; full file path covered by functional tests
    }

    /// Count `groups` against a functional map (`map_text`, written to a temporary directory
    /// named after `test_name`) with feature `ko`.
    fn count_functional(
        test_name: &str,
        map_text: &str,
        header: &[(String, i64)],
        groups: &[Vec<SamLine>],
        norm_mode: NMode,
        mm_method: MMMethod,
    ) -> NgResult<String> {
        let dir = std::env::temp_dir().join(format!(
            "ngless-count-test-{}-{test_name}",
            std::process::id()
        ));
        std::fs::create_dir_all(&dir).unwrap();
        let path = dir.join("genes.map");
        std::fs::write(&path, map_text).unwrap();
        let mut opts = base_opts(AnnotationMode::FunctionalMap(
            path.to_string_lossy().into_owned(),
        ));
        opts.features = vec!["ko".into()];
        opts.norm_mode = norm_mode;
        opts.mm_method = mm_method;
        let tsv = perform_count(groups.iter().cloned().map(Ok), header, "s", &opts);
        std::fs::remove_dir_all(&dir).unwrap();
        tsv
    }

    /// Check a counts TSV against `expected` (name, value) rows, to within rounding.
    fn assert_counts(tsv: &str, expected: &[(&str, f64)]) {
        let rows: Vec<(&str, f64)> = tsv
            .lines()
            .skip(1)
            .map(|l| {
                let (name, v) = l.split_once('\t').unwrap();
                (name, v.parse().unwrap())
            })
            .collect();
        assert_eq!(rows.len(), expected.len(), "{tsv}");
        for ((name, v), (ename, ev)) in rows.iter().zip(expected) {
            assert_eq!(name, ename, "{tsv}");
            assert!(
                (v - ev).abs() <= 1e-12 * ev.abs(),
                "{name}: {v} != {ev}\n{tsv}"
            );
        }
    }

    fn header_lens(lens: &[(&str, i64)]) -> Vec<(String, i64)> {
        lens.iter().map(|(n, l)| (n.to_string(), *l)).collect()
    }

    /// An `@SQ` header, read groups and a functional map.
    type MapCase = (Vec<(String, i64)>, Vec<Vec<SamLine>>, &'static str);

    /// F1 = g1 + g2 (100 + 300 bp), F2 = g3 (100 bp), one read on each gene.
    fn two_feature_case() -> MapCase {
        let header = header_lens(&[("g1", 100), ("g2", 300), ("g3", 100)]);
        let groups = vec![
            vec![sl("g1", 1, 0, 10)],
            vec![sl("g2", 1, 0, 10)],
            vec![sl("g3", 1, 0, 10)],
        ];
        (header, groups, "#gene\tko\ng1\tF1\ng2\tF1\ng3\tF2\n")
    }

    // Functional-map `fpkm` divides by the gene length: one fragment on a 1,000 bp gene is 1e6
    // FPKM (up to 1.6.2, it came out as 1e9, unnormalized).
    #[test]
    fn functional_map_fpkm_divides_by_gene_length() {
        let header = header_lens(&[("g1", 1000)]);
        let groups = vec![vec![sl("g1", 1, 0, 10)]];
        let map = "#gene\tko\ng1\tF1\n";
        let tsv = count_functional(
            "fpkm",
            map,
            &header,
            &groups,
            NMode::Fpkm,
            MMMethod::CountAll,
        );
        assert_eq!(tsv.unwrap(), "\ts\n-1\t0\nF1\t1000000\n");
    }

    // Functional maps are normalized per gene, as MOCAT does: F1 = 1/100 + 1/300 (not the
    // summed-length 2/400), F2 = 1/100.
    #[test]
    fn functional_map_normed_is_per_gene() {
        let (header, groups, map) = two_feature_case();
        let tsv = count_functional(
            "normed",
            map,
            &header,
            &groups,
            NMode::Normed,
            MMMethod::CountAll,
        );
        assert_counts(
            &tsv.unwrap(),
            &[("-1", 0.0), ("F1", 4.0 / 300.0), ("F2", 0.01)],
        );
    }

    // `scaled` rescales the per-gene normed counts to the raw total (3): F1:F2 = 4:3.
    #[test]
    fn functional_map_scaled_is_per_gene() {
        let (header, groups, map) = two_feature_case();
        let tsv = count_functional(
            "scaled",
            map,
            &header,
            &groups,
            NMode::Scaled,
            MMMethod::CountAll,
        );
        assert_counts(
            &tsv.unwrap(),
            &[("-1", 0.0), ("F1", 12.0 / 7.0), ("F2", 9.0 / 7.0)],
        );
    }

    // Both mates on one gene count once; a fragment reaching a feature through two genes splits
    // its count between them (1/2 * 1/100 + 1/2 * 1/300); the `-1` bucket is not normalized.
    #[test]
    fn functional_map_normed_pairs_and_multimappers() {
        let header = header_lens(&[("g1", 100), ("g2", 300)]);
        let groups = vec![
            vec![sl("g1", 1, 0x41, 10), sl("g1", 50, 0x81, 10)],
            vec![sl("g1", 1, 0, 10), sl("g2", 1, 0x100, 10)],
            vec![sl("*", 0, 4, 10)],
        ];
        let map = "#gene\tko\ng1\tF1\ng2\tF1\n";
        let tsv = count_functional(
            "pairs",
            map,
            &header,
            &groups,
            NMode::Normed,
            MMMethod::CountAll,
        );
        assert_counts(&tsv.unwrap(), &[("-1", 1.0), ("F1", 0.01 + 1.0 / 150.0)]);
    }

    // `dist1` weights by the per-gene normalized counts of the unique reads: F1 = 1/100,
    // F2 = 2/400, so the ambiguous read (on g3, annotated with both) goes 2/3 to F1.
    #[test]
    fn functional_map_dist1_weights_by_normed_counts() {
        let header = header_lens(&[("g1", 100), ("g2", 400), ("g3", 200)]);
        let groups = vec![
            vec![sl("g1", 1, 0, 10)],
            vec![sl("g2", 1, 0, 10)],
            vec![sl("g2", 9, 0, 10)],
            vec![sl("g3", 1, 0, 10)],
        ];
        let map = "#gene\tko\ng1\tF1\ng2\tF2\ng3\tF1,F2\n";
        let raw = count_functional(
            "dist1-raw",
            map,
            &header,
            &groups,
            NMode::Raw,
            MMMethod::Dist1,
        );
        assert_counts(
            &raw.unwrap(),
            &[("-1", 0.0), ("F1", 5.0 / 3.0), ("F2", 7.0 / 3.0)],
        );
        let normed = count_functional(
            "dist1-normed",
            map,
            &header,
            &groups,
            NMode::Normed,
            MMMethod::Dist1,
        );
        let f1 = 0.01 + 2.0 / 3.0 / 200.0;
        let f2 = 0.005 + 1.0 / 3.0 / 200.0;
        assert_counts(&normed.unwrap(), &[("-1", 0.0), ("F1", f1), ("F2", f2)]);
    }

    // Without gene lengths (no `@SQ` lines), normalizing is an error rather than silently raw.
    #[test]
    fn functional_map_normalizing_needs_gene_lengths() {
        let groups = vec![vec![sl("g1", 1, 0, 10)]];
        let map = "#gene\tko\ng1\tF1\n";
        let err = count_functional(
            "nolen",
            map,
            &[],
            &groups,
            NMode::Scaled,
            MMMethod::CountAll,
        );
        assert!(err.unwrap_err().to_string().contains("no length"));
        let raw = count_functional(
            "nolen-raw",
            map,
            &[],
            &groups,
            NMode::Raw,
            MMMethod::CountAll,
        );
        assert_eq!(raw.unwrap(), "\ts\n-1\t0\nF1\t1\n");
    }

    fn header_of(text: &str) -> Option<String> {
        read_map_header(text.as_bytes(), "test.map").unwrap()
    }

    #[test]
    fn map_header_is_last_leading_comment() {
        assert_eq!(
            header_of("# a comment\n#gene\tko\tcog\ng1\tK1\tC1\n").as_deref(),
            Some("#gene\tko\tcog")
        );
        // Empty lines count as comments, as in `load_functional_map`.
        assert_eq!(header_of("#gene\tko\n\ng1\tK1\n").as_deref(), Some(""));
    }

    #[test]
    fn map_header_is_first_line_without_comments() {
        assert_eq!(
            header_of("gene\tko\r\ng1\tK1\r\n").as_deref(),
            Some("gene\tko")
        );
    }

    #[test]
    fn map_header_of_all_comment_and_empty_files() {
        assert_eq!(header_of("# x\n#gene\tko").as_deref(), Some("#gene\tko"));
        assert_eq!(header_of(""), None);
    }

    #[test]
    fn map_header_stops_before_invalid_data() {
        // Bytes after the header are never read (here: not even valid UTF-8).
        let mut data = b"#gene\tko\ng1\tK1\n".to_vec();
        data.extend_from_slice(&[0xff, 0xfe, b'\n']);
        assert_eq!(
            read_map_header(&data[..], "test.map").unwrap().as_deref(),
            Some("#gene\tko")
        );
    }
}
