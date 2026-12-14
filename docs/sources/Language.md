# NGLess Language

This document describes the NGLess language.

## Tokenization

Tokenization follows the standard C-family rules. A word is anything that
matches `[A-Za-z_][A-Za-z_0-9]*`. The language is case-sensitive. All files are
assumed to be in UTF-8.

Both LF and CRLF are accepted as line endings (Unix-style LF is preferred).

A semicolon (;) can be used as an alternative to a new line. Any spaces (and
only space characters) following a semicolon are ignored. *This feature is
intended for inline scripts at the command line (passed with the ``-e``
option), its use for scripts is heavily discouraged and may trigger an error in
the future.*

Script-style (# to EOL), C-style (/* to \*/) and C++-style (// to EOL) comments
are all recognised. Comments are effectively removed prior to any further
parsing as are empty lines.

Strings are denoted with single or double quotes and standard backslashed
escapes apply (\\n for newline, ...).

A symbol is denoted as a token surrounded by curly braces (e.g., ``{symbol}``
or ``{gene}``).

Integers are specified as decimals ``[0-9]+`` or as hexadecimals
``0x[0-9a-fA-F]+``.

## Version declaration

The first line (ignoring comments and empty lines) of an NGLess file MUST be a
version declaration:

    ngless "1.7"

The version declaration is optional in an inline script (passed on the command
line with the ``-e`` option), which then uses the current version.


## Module Import Statements

Following the version statement, optional import statements are allowed, using
the syntax `import "<MODULE>" version "<VERSION>"`. For example:

    import "batch" version "1.7"

This statement indicates that the ``batch`` module, version ``1.7`` should be
used in this script. Built-in modules now track the NGLess version, so new
scripts should import built-in modules at the same version as the script.

Only a predefined set of modules can be imported (these are shipped with
NGLess). To import user-written modules, the user MUST use the _local import_
statement, e.g.:

    local import "batch" version "1.7"

Import statements MUST immediately follow the version declaration (or, in an
inline script without a version declaration, start the script).

### Blocks

Blocks are defined by indentation in multiples of 4 spaces. To avoid confusion,
TAB characters are not allowed.

Blocks are used for conditionals and `using` statements.

## Data types

NGless supports the following basic types:

- String
- Integer
- Double
- Bool
- Symbol
- Filename
- Shortread
- Shortreadset
- Mappedread
- Mappedreadset

In addition, it supports the composite type List of X where X is a basic type.
Lists are built with square brackets (e.g., [1,2,3]). All elements of a list
must have the same data type.

### String

A string can start with either a quote `(U+0022, ")` or a single quote
`(U+0027,')` or and end with the same character. They can contain any number
of characters.

Special sequences start with `\`: `\n` (line feed), `\r` (carriage
return), `\t` (tab), and `\\` (a backslash). Any other character after a `\`
stands for itself, so `\'` and `\"` are quotation marks.

### Integer

Integers are specified as decimals `[0-9]+` or as hexadecimals
`0x[0-9a-fA-F]+`. The prefix `-` denotes a negative number.

Integers are 64-bit signed values, so they range from -9223372036854775808
(i.e., -2^63) to 9223372036854775807 (2^63 - 1). Doubles are
64-bit floating point numbers. A literal outside this range is an error (as
the `-` is not part of the literal, the smallest value must be written as
`-9223372036854775807 - 1`).

### Double

Doubles are specified as decimals `[0-9]+` with the decimal point serving as a
separator. The prefix `-` denotes a negative number.

Doubles and Integers are considered numeric types.

### Boolean

The two boolean constants are `True` and `False` (which can also be written
`true` or `false`).

### Symbol

A symbol is denoted as a token surrounded by curly braces (e.g., `{symbol}` or
`{drop}`). Symbols are used as function arguments to indicate that there is
only a limited set of allowed values for that argument. Additionally, unlike
Strings, no operations can be performed with Symbols.

## Variables

NGless is a statically typed language and variables are typed. Types are
automatically inferred from context.

Assignment is performed with `=` operator:

    variable = value

A variable whose name consists only of uppercase letters (e.g., `OUTPUT`) is a
constant and can only be assigned to once. A name containing any other
character, such as an underscore or a digit (e.g., `OUTPUT_DIR`), is a normal
variable.


## Operators

### Unary

The operator `(-)` returns the symmetric of its numeric argument.

The operator `len` returns the length of a ShortRead.

The operator `not` negates its boolean argument

## Binary

All operators can only be applied to numeric types. Mixing integers and doubles
returns a double. Arithmetic on two integers is exact: a result outside the
64-bit integer range is an error. Comparisons are also exact, including between
an integer and a double. The following binary operators are used for arithmetic:

    + - * < > >= <= == !=

The `+` operator can also perform concatenation of String objects.


The `</>` operator is used to concatenate two Strings while also adding a '/'
character between them. This is useful for concatenating file paths. Using it
on anything other than two Strings is an error.

### Associativity and precedence

Binary operators follow the usual precedence rules (the same ones as Python): `*` binds
tightest, then `+`, `-` and `</>`, and the comparisons (`< > <= >= == !=`) bind loosest.
`not` binds looser still. Operators of equal precedence group to the left:

    1 + 2 * 3       # 7
    10 - 4 - 3      # 3
    5 - 3 == 2      # True

Unlike Python, comparisons do not chain: `1 < 2 < 3` means `(1 < 2) < 3`, which is a type
error rather than `True`.

There is no division operator.

## Indexing

A single element of a list is accessed with an integer index between brackets,
counting from 0 (e.g., `samples[0]`, or `ARGV[1]`). Lists cannot be sliced.

A ShortRead can be sliced (but not indexed by a single position), which returns
a ShortRead with the given range of bases (and their qualities). The range is
given by two integer expressions separated by `:`, both of which are optional:

* `read[:]` - the whole read
* `read[10:]` - from position 10 until the end of the read
* `read[:10]` - from position 0 until 10 (exclusive)
* `read[10:20]` - from position 10 until 20 (exclusive)

## Conditionals

Conditionals work as in Python. For example:

    if 5 > 10:
       val = 10
    else:
       val = 20

Conditionals can be nested. An `else` belongs to the `if` at the same
indentation.

A variable that is assigned only in some branches of a conditional (for
example, in an `if` without an `else`) may not have a value afterwards. Using
it produces a warning when the script is checked, and, if no branch that
assigns it was executed, an error when the script runs.

## Functions

Functions are called with parentheses:

    result = f(arg, arg1=2)

Functions have a single positional parameter, all other must be given by name:

    unique(reads, max_copies=2)

The exception is constructs which take a block: they take a single positional
parameter and a block. The block is passed using the ``using`` keyword:

    reads = preprocess(reads) using |read|:
        block
        ...

The `|read|` syntax defines an unnamed (lambda) function, which takes a
variable called `read`. The function body is the following block.

There is no possibility of defining new functions within the language. Only
built-in functions or those added by modules can be used.

## Methods

Methods are called using the syntax `object . methodName ( <ARGS> )`. As with
functions, one argument may be unnamed, all others must be passed by name.

## Grammar


This is the extended Backus-Naur form grammar for the NGLess language (using
the [ISO
14977](https://en.wikipedia.org/wiki/Extended_Backus%E2%80%93Naur_form)
conventions). Briefly,  the comma (`,`) is used for concatenation, `[x]`
denotes _optional_, and `{x}` denotes _zero or more of `x`_.


    string = ? a quoted string, produced by the tokenizer ? ;
    word = ? a word produced by the tokenizer ? ;
    
    eol =
        ';'
        | '\n' {'\n'}
        ;
    
    
    ngless = [header], body;
    
    header = {eol}, ngless_version, {eol}, {import}, {eol}
    
    ngless_version = "ngless", string, eol ;
    
    import = ["local"],  "import", string, "version", string, eol ;
    
    body = {expression, eol} ;
    
    expression =
                conditional
                | "discard"
                | "continue"
                | assignment
                | innerexpression
                ;
    
    innerexpression = comparison ;

    comparison = additive, { ("==" | "!=" | "<=" | "<" | ">=" | ">"), additive } ;
    additive = multiplicative, { ('+' | '-' | "</>"), multiplicative } ;
    multiplicative = left_expression, { '*', left_expression } ;
    
    left_expression =  uoperator
                        | method_call
                        | indexexpr
                        | base_expression
                        ;
    
    base_expression = pexpression
                       | funccall
                       | listexpr
                       | constant
                       | variable
                       ;
    
    pexpression = '(', innerexpression, ')' ;
    
    constant =
            "true"
            | "True"
            | "false"
            | "False"
            | double
            | integer
            | symbol
            ;
    
    double = integer, '.', integer ;
    integer = digit, {digit} ;
    digit = '0' | '1' | '2' | '3' | '4' | '5' | '6' | '7' | '8' | '9' ;
    symbol = '{', word, '}' ;
    
    
    indentation = ' ', {' '} ;

    uoperator =
            lenop
            | unary_minus
            | not_expr
            ;
    
    lenop = "len", '(', expression, ')'
    unary_minus = '-', base_expression ;
    not_expr = "not", innerexpression ;
    
    funccall = paired
            | word,  '(', innerexpression, kwargs, ')', [ funcblock ]
            ;
    
    (* paired is a special-case function with two arguments *)
    paired = "paired", '(', innerexpression, ',', innerexpression,  kwargs ;

    funcblock = "using", '|', [ variablelist ], '|', ':', block ;
    
    
    kwargs = {',', variable, '=', innerexpression} ;
    
    assignment = variable, '=', expression ;
    
    method_call = base_expression, '.', word, '(', [ method_args ], ')';
    method_args =
            innerexpression, kwargs
            | variable, '=', innerexpression, kwargs
            ; (* note that kwargs is defined as starting with a comma *)
    
    indexexpr = base_expression, '[', [ indexing ], ']' ;
    
    indexing = [ innerexpression  ], ':', [ innerexpression ] ;
    
    listexpr = '[', [ list_contents ] , ']' ;
    list_contents = innerexpression, {',', innerexpression } ;
    
    conditional = "if",  innerexpression, ':',  block, [ elseblock ] ;
    elseblock = "else", ':', block ;
    block = eol, indentation, expression, eol, {indentation, expression, eol} ;
    
    variablelist = variable, {',', variable} ;
    variable = word ;

