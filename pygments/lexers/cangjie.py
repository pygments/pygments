"""
    pygments.lexers.cangjie
    ~~~~~~~~~~~~~~~~~~~~~~~

    Lexer for the Cangjie programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re
from pygments.lexer import ExtendedRegexLexer, include, bygroups, default
from pygments.token import (
    Comment,
    Operator,
    Keyword,
    Name,
    String,
    Number,
    Punctuation,
    Whitespace,
)

_STRING_ESCAPE = r'\\([\\abfnrtv"\'$0]|u\{[a-fA-F0-9]{1,8}\})'

# Cangjie identifiers follow XID_Start/XID_Continue on NFC text.  Python's
# Unicode-aware \w is a close approximation for lexer purposes.
_IDENT = r"[^\W\d]\w*"
_IDENT_LOWER = r"[a-z_]\w*"
_IDENT_UPPER = r"(?![a-z_])" + _IDENT
_DOTTED_IDENT = _IDENT + r"(?:\." + _IDENT + r")*"
_MACRO_IDENT = r"\$(?:" + _IDENT + r"|\d+)"

_ANALYSE_GATES = [
    re.compile(
        r"\bfunc\s+" + _IDENT + r"\s*(?:<[^()\n]*>)?\s*"
        r"\([^)\n]*\)[ \t]*:[ \t]*(?:" + _IDENT + r"|[\[(])"
    ),
    re.compile(
        r"^[ \t]*main\s*\([^)\n]*\)[ \t]*"
        r"(?::[ \t]*(?:" + _IDENT + r"|[\[(]))?[ \t]*\{",
        re.MULTILINE,
    ),
    re.compile(r"\boperator\s+func\b"),
    re.compile(r"\bmacro\s+package\b"),
    re.compile(r"\b(?:IntNative|UIntNative)\b"),
    re.compile(r"\bVArray\s*<"),
    re.compile(r"\bprop\s+" + _IDENT + r"\s*:"),
    re.compile(
        r"\b(?:class|interface|enum)\s+" + _IDENT + r"\s*<:\s*" + _IDENT
    ),
]
_ANALYSE_PATTERNS = [
    (re.compile(r"^package\s+" + _IDENT, re.MULTILINE), 0.05),
    (re.compile(r"^import\s+" + _IDENT, re.MULTILINE), 0.1),
    (re.compile(r"\bfunc\s+" + _IDENT), 0.5),
    (re.compile(r"\binit\s*\("), 0.3),
    (re.compile(r"\blet\s+" + _IDENT), 0.2),
    (re.compile(r"\bvar\s+" + _IDENT), 0.05),
    (re.compile(r"\bconst\s+" + _IDENT), 0.1),
    (re.compile(r"\bstruct\s+" + _IDENT), 0.15),
    (re.compile(r"\binterface\s+" + _IDENT), 0.15),
    (re.compile(r"\bextend\s+" + _IDENT), 0.25),
    (re.compile(r"\benum\s+" + _IDENT), 0.1),
    (re.compile(r"quote\("), 0.4),
    (re.compile(r"case\s+.*=>"), 0.3),
    (re.compile(r"match\s*\("), 0.25),
    (re.compile(r"\$\{"), 0.1),
    (re.compile(r"\$\(" + _IDENT), 0.1),
    (
        re.compile(
            r"\b(Int8|Int16|Int32|Int64|IntNative|Float16|Float32|Float64|"
            r"UInt8|UInt16|UInt32|UInt64)\b"
        ),
        0.15,
    ),
    (re.compile(r"^@" + _IDENT, re.MULTILINE), 0.1),
    (re.compile(r"^[ \t]*main\s*\(", re.MULTILINE), 0.1),
    (re.compile(r"<:\s*" + _IDENT), 0.25),
    (re.compile(r"Option<"), 0.1),
    (re.compile(r"\boverride\s+func"), 0.2),
    (re.compile(r"\bmut\s+func"), 0.2),
    (re.compile(r"\bsealed\s+(class|interface)"), 0.15),
    (re.compile(r"\bopen\s+(class|interface)"), 0.15),
    (re.compile(r"\babstract\s+class"), 0.05),
]
_MACRO_FUNC_PATTERN = re.compile(r"\bmacro\s+" + _IDENT)


def _raw_string_callback(lexer, match, ctx):
    """Callback for raw strings with variable # delimiter count."""
    start_pos = match.start()
    opening = match.group(0)

    delimiter_count = len(opening) - 1
    quote = opening[-1]
    closing_delimiter = quote + "#" * delimiter_count

    text = ctx.text
    search_pos = match.end()
    end_pos = text.find(closing_delimiter, search_pos, ctx.end)

    if end_pos != -1:
        end_pos += len(closing_delimiter)
        yield start_pos, String, text[start_pos:end_pos]
        ctx.pos = end_pos
    else:
        yield start_pos, String, opening
        ctx.pos = match.end()


def _multiline_comment_callback(lexer, match, ctx):
    """Callback for nested multiline comments - yields single token."""
    start_pos = match.start()
    text = ctx.text
    pos = match.end()
    level = 1

    while pos < ctx.end and level > 0:
        if text[pos : pos + 2] == "/*":
            level += 1
            pos += 2
        elif text[pos : pos + 2] == "*/":
            level -= 1
            pos += 2
        else:
            pos += 1

    yield start_pos, Comment.Multiline, text[start_pos:pos]
    ctx.pos = pos


__all__ = ["CangjieLexer"]


def _build_keyword_map():
    keyword_map = {}
    keywords = {
        "if",
        "else",
        "for",
        "while",
        "do",
        "match",
        "case",
        "where",
        "try",
        "catch",
        "finally",
        "throw",
        "return",
        "break",
        "continue",
        "in",
        "mut",
        "static",
        "unsafe",
        "foreign",
        "operator",
        "spawn",
        "synchronized",
        "main",
        "quote",
        "this",
        "super",
        "as",
        "is",
        "with",
        "inout",
        "true",
        "false",
        "perform",
        "resume",
        "handle",
        "common",
        "specific",
        "features",
        "public",
        "private",
        "protected",
        "internal",
        "override",
        "redef",
        "sealed",
        "open",
        "abstract",
    }
    declarations = {
        "package",
        "import",
        "func",
        "let",
        "var",
        "const",
        "class",
        "struct",
        "interface",
        "enum",
        "extend",
        "prop",
        "type",
        "macro",
        "init",
    }
    types = {
        "Int8",
        "Int16",
        "Int32",
        "Int64",
        "IntNative",
        "UInt8",
        "UInt16",
        "UInt32",
        "UInt64",
        "UIntNative",
        "Float16",
        "Float32",
        "Float64",
        "Bool",
        "Byte",
        "Rune",
        "Unit",
        "Nothing",
        "Any",
        "This",
        "Array",
        "VArray",
        "Option",
        "String",
        "Range",
        "ArrayList",
        "HashMap",
        "HashSet",
        "Exception",
        "IllegalArgumentException",
        "OverflowException",
        "NoneValueException",
        "NegativeArraySizeException",
    }
    builtins = {
        "println",
        "print",
        "hash",
        "toString",
        "compareTo",
        "equals",
    }
    for kw in keywords:
        keyword_map[kw] = Keyword
    for kw in declarations:
        keyword_map[kw] = Keyword.Declaration
    for kw in types:
        keyword_map[kw] = Keyword.Type
    for kw in builtins:
        keyword_map[kw] = Name.Builtin
    return keyword_map


_KEYWORD_MAP = _build_keyword_map()

# Negative lookahead used by the fast identifier path so words with dedicated
# declaration/statement/keyword rules are handled by those states instead.
_UNRESERVED_IDENT_START = (
    r"(?!(?:"
    + "|".join(
        re.escape(word) for word in sorted(_KEYWORD_MAP, key=len, reverse=True)
    )
    + r")\b)"
)

_CONTEXTUAL_KEYWORDS = frozenset(
    {
        "abstract",
        "open",
        "sealed",
        "override",
        "redef",
        "internal",
    }
)


class CangjieLexer(ExtendedRegexLexer):
    name = "Cangjie"
    aliases = ["cangjie"]
    filenames = ["*.cj"]
    mimetypes = ["text/x-cangjie", "application/x-cangjie"]
    url = "https://cangjie-lang.cn/"
    version_added = "2.22"
    priority = 0.1

    tokens = {
        "root": [
            include("whitespace"),
            include("annotations"),
            (r"(~init)(\s*)(?=\()", Keyword.Declaration, "init_params"),
            include("expressions_early"),
            include("expressions_unreserved"),
            include("package_import"),
            include("declarations"),
            include("statements"),
            include("expressions_late"),
        ],
        "whitespace": [
            (r"[^\S\n]+", Whitespace),
            (r"//[^\n]*", Comment.Single),
            (r"/\*", _multiline_comment_callback),
            (r"\n", Whitespace),
        ],
        "annotations": [
            (
                r"(@" + _IDENT + r")(\[)",
                bygroups(Name.Decorator, Punctuation),
                "annotation_args",
            ),
            (r"(@" + _IDENT + r")", Name.Decorator),
            (r"(@!)", Name.Decorator),
        ],
        "annotation_common": [
            (r"\\[\[\]()]", String.Escape),
            (r"\$\{", String.Interpol, "string_interpolation"),
            (r"\$\(", Name.Variable, "macro_interpolation"),
            (_MACRO_IDENT, Name.Variable),
            (r"`" + _IDENT + r"`", Name.Variable),
        ],
        "annotation_args": [
            include("annotation_common"),
            (r"\]", Punctuation, "#pop"),
            (r"\)", Punctuation, "#pop:2"),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            (r",", Punctuation),
            (r"\[", Punctuation, "#push"),
            (r"\{", Punctuation, "annotation_brace"),
            include("annotation_expr"),
        ],
        "annotation_expr": [
            (r"\(", Punctuation, "annotation_paren"),
            (r"(" + _IDENT + r")", Name.Class),
            (r":", Punctuation),
            include("operators"),
            include("literals"),
            include("strings"),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
        ],
        "annotation_paren": [
            include("annotation_common"),
            (r"\)", Punctuation, "#pop"),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            (r",", Punctuation),
            (r"\{", Punctuation, "annotation_brace"),
            include("annotation_expr"),
        ],
        "annotation_brace": [
            include("annotation_common"),
            (r"\{", Punctuation, "#push"),
            (r"\}", Punctuation, "#pop"),
            (r"\[", Punctuation, "#push"),
            (r"\]", Punctuation, "#pop"),
            (r",", Punctuation),
            include("annotation_expr"),
        ],
        "package_import": [
            (
                r"(package)(\s+)(" + _DOTTED_IDENT + r")",
                bygroups(Keyword.Namespace, Whitespace, Name.Namespace),
            ),
            (
                r"(public|protected|internal)(\s+)(package)(\s+)(" + _DOTTED_IDENT + r")",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword.Namespace,
                    Whitespace,
                    Name.Namespace,
                ),
            ),
            (
                r"(import)(\s+)(" + _DOTTED_IDENT + r"\.)(\*)",
                bygroups(Keyword.Namespace, Whitespace, Name.Namespace, Operator),
            ),
            (
                r"(import)(\s+)(" + _DOTTED_IDENT + r"\.)(\{)",
                bygroups(Keyword.Namespace, Whitespace, Name.Namespace, Punctuation),
                "import_braces",
            ),
            (
                r"(import)(\s+)(" + _DOTTED_IDENT + r")",
                bygroups(Keyword.Namespace, Whitespace, Name.Namespace),
            ),
            (
                r"(import)(\s+)(" + _DOTTED_IDENT + r")(\s+)(as)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword.Namespace,
                    Whitespace,
                    Name.Namespace,
                    Whitespace,
                    Keyword,
                    Whitespace,
                    Name,
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(import)",
                bygroups(Keyword, Whitespace, Keyword.Namespace),
            ),
        ],
        "import_braces": [
            (r"\}", Punctuation, "#pop"),
            (r",", Punctuation),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            (_IDENT_LOWER, Name.Function),
            (_IDENT_UPPER, Name.Class),
        ],
        "declarations": [
            (
                r"(public|private|protected|internal)(\s+)(func)(\s+)(" + _IDENT + r")(\s*)(?=[<(])",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Function,
                    Whitespace,
                ),
                "func_params",
            ),
            (
                r"(public|private|protected|internal)(\s+)(func)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Function
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(class|struct|interface|enum|extend)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Class
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(prop)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Property
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(let|var|const)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Variable
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(init)(\s*)(?=\()",
                bygroups(Keyword, Whitespace, Keyword.Declaration, Whitespace),
                "init_params",
            ),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(" + _IDENT + r")(\s*)(?=[<(])",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Function,
                    Whitespace,
                ),
                "func_params",
            ),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Function
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(package)(\s+)(" + _DOTTED_IDENT + r")",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword,
                    Whitespace,
                    Keyword.Namespace,
                    Whitespace,
                    Name.Namespace,
                ),
            ),
            (
                r"(override|redef)(\s+)(func)(\s+)(" + _IDENT + r")(\s*)(?=[<(])",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Function,
                    Whitespace,
                ),
                "func_params",
            ),
            (
                r"(override|redef)(\s+)(func)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Function
                ),
            ),
            (
                r"(override|redef)(\s+)(func)",
                bygroups(Keyword, Whitespace, Keyword.Declaration),
            ),
            (
                r"(sealed|open|abstract)(\s+)(func)(\s+)(" + _IDENT + r")(\s*)(?=[<(])",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Function,
                    Whitespace,
                ),
                "func_params",
            ),
            (
                r"(sealed|open|abstract)(\s+)(func)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Function
                ),
            ),
            (
                r"(sealed|open|abstract)(\s+)(class|interface|struct)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword.Declaration,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Class,
                ),
            ),
            (
                r"(features)(\s*)(\{)",
                bygroups(Keyword, Whitespace, Punctuation),
            ),
            (
                r"(func)(\s+)(" + _IDENT + r")(\s*)(?=\()",
                bygroups(Keyword.Declaration, Whitespace, Name.Function, Whitespace),
                "func_params",
            ),
            (
                r"(func)(\s+)(" + _IDENT + r")(\s*)(<)",
                bygroups(
                    Keyword.Declaration,
                    Whitespace,
                    Name.Function,
                    Whitespace,
                    Punctuation,
                ),
                "generic_params",
            ),
            (
                r"(func)(\s+)(" + _IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name.Function),
            ),
            (
                r"(class|struct|interface|enum|extend)(\s+)(" + _IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name.Class),
            ),
            (
                r"(type)(\s+)(" + _IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name),
            ),
            (
                r"(prop)(\s+)(" + _IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name.Property),
            ),
            (
                r"(macro)(\s+)(package)(\s+)(" + _DOTTED_IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Namespace, Whitespace, Name.Namespace
                ),
            ),
            (
                r"(macro)(\s+)(" + _IDENT + r")(\s*)(?=[<(])",
                bygroups(Keyword.Declaration, Whitespace, Name.Function, Whitespace),
                "func_params",
            ),
            (
                r"(macro)(\s+)(" + _IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name.Function),
            ),
            (
                r"(foreign)(\s+)(func)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Function,
                ),
            ),
            (
                r"(foreign)(\s+)(func)",
                bygroups(Keyword, Whitespace, Keyword.Declaration),
            ),
            (
                r"(foreign)(\s+)(class|struct)",
                bygroups(Keyword, Whitespace, Keyword.Declaration),
            ),
            (
                r"(sealed)(\s+)(abstract)(\s+)(class)",
                bygroups(
                    Keyword.Declaration,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Keyword.Declaration,
                ),
            ),
            (
                r"(sealed)(\s+)(class)",
                bygroups(Keyword.Declaration, Whitespace, Keyword.Declaration),
            ),
            (
                r"(sealed)(\s+)(interface)",
                bygroups(Keyword.Declaration, Whitespace, Keyword.Declaration),
            ),
            (
                r"(abstract)(\s+)(class)",
                bygroups(Keyword.Declaration, Whitespace, Keyword.Declaration),
            ),
            (
                r"(open)(\s+)(class|interface)",
                bygroups(Keyword.Declaration, Whitespace, Keyword.Declaration),
            ),
            (
                r"(operator)(\s+)(func)",
                bygroups(Keyword.Declaration, Whitespace, Keyword.Declaration),
            ),
            (
                r"(let|var|const)(\s+)(" + _IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name.Variable),
            ),
            (r"(init)(\s*)(?=\()", Keyword.Declaration, "init_params"),
            (r"(~init)(\s*)(?=\()", Keyword.Declaration, "init_params"),
        ],
        "func_params": [
            (r"\(", Punctuation, "params"),
            (r":", Punctuation),
            (r"\{", Punctuation, ("#pop", "block")),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            default("root"),
        ],
        "params": [
            include("whitespace"),
            (
                r"(" + _IDENT + r")(!)(:)",
                bygroups(Name.Variable, Operator, Punctuation),
            ),
            (r"(" + _IDENT + r")(:)", bygroups(Name.Variable, Punctuation)),
            (
                r"(var|let|public|private|protected|internal)(\s+)(" + _IDENT + r")(!)(:)",
                bygroups(
                    Keyword.Declaration,
                    Whitespace,
                    Name.Variable,
                    Operator,
                    Punctuation,
                ),
            ),
            (
                r"(var|let|public|private|protected|internal)(\s+)(" + _IDENT + r")(:)",
                bygroups(Keyword.Declaration, Whitespace, Name.Variable, Punctuation),
            ),
            (r"\)", Punctuation, "#pop"),
            (r",", Punctuation),
            include("types"),
            include("expressions"),
        ],
        "init_params": [
            (r"\(", Punctuation, "params"),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            default("root"),
        ],
        "generic_params": [
            (
                r"(\s*)(>)(\s*)(\()",
                bygroups(Whitespace, Punctuation, Whitespace, Punctuation),
                ("#pop", "params"),
            ),
            (r">", Punctuation, "#pop"),
            (r",", Punctuation),
            (r"(" + _IDENT + r")", Name),
            (r"(where)", Keyword),
            (r"(<:)", Operator),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            include("types"),
        ],
        "types": [
            (
                r"(" + _IDENT + r")(<)",
                bygroups(Name.Class, Punctuation),
                "generic_type_args",
            ),
            (r"(" + _IDENT + r")(\?)", bygroups(Name.Class, Operator)),
            (r"\?", Operator),
            (r"(" + _IDENT + r")", Name.Class),
        ],
        "types_no_nullable": [
            (
                r"(" + _IDENT_UPPER + r")(<)",
                bygroups(Name.Class, Punctuation),
                "generic_type_args",
            ),
            (r"\?", Operator),
            (r"(" + _IDENT_UPPER + r")", Name.Class),
        ],
        "generic_type_args": [
            (r">", Punctuation, "#pop"),
            (r",", Punctuation),
            (r"->", Operator),
            (r"(\$" + _IDENT + r")", Name.Variable),
            (r"(\$\()", bygroups(Name.Variable), "macro_interpolation"),
            (r"(\$)", Keyword),
            (r"\(", Punctuation, "tuple_type"),
            (r"(\d+)", Number.Integer),
            include("types"),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
        ],
        "tuple_type": [
            (r"\)", Punctuation, "#pop"),
            (r"->", Operator),
            (r",", Punctuation),
            (r":", Punctuation),
            (r"\(", Punctuation, "#push"),
            include("types"),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
        ],
        "statements": [
            (r"(if)(?=\s*\()", Keyword, "condition"),
            (r"(while)(?=\s*\()", Keyword, "condition"),
            (r"(for)(\s*)(\()", bygroups(Keyword, Whitespace, Punctuation), "for_loop"),
            (r"(match)(\s*)(\()", bygroups(Keyword, Whitespace, Punctuation), "match_expr"),
            (r"(match)(\s*)(\{)", bygroups(Keyword, Whitespace, Punctuation), "match_block"),
            (r"(case)(?=\s+)", Keyword, "case_pattern"),
            (r"(try)(\s*)(\()", bygroups(Keyword, Whitespace, Punctuation), "try_resource"),
            (r"(catch)(?=\s*\()", Keyword, "catch_param"),
            (
                (
                    r"(?:else|do|finally|throw|return|break|continue|spawn|"
                    r"synchronized|handle|perform|resume|in|where|mut|static|"
                    r"with)\b"
                ),
                Keyword,
            ),
            (
                r"(internal)(?=[ \t]+(?:static|const|mut|operator|open|sealed|"
                r"abstract|override|redef|foreign)\b)",
                Keyword,
            ),
            (r"(try)(?=\s*\{)", Keyword),
            (r"(unsafe)(?=\s*\{)", Keyword),
            (
                r"(const)(\s+)(func)",
                bygroups(Keyword.Declaration, Whitespace, Keyword.Declaration),
            ),
        ],
        "condition": [
            (r"\(", Punctuation),
            (r"\)", Punctuation, "#pop"),
            (r"(let)", Keyword.Declaration),
            include("expressions"),
        ],
        "for_loop": [
            (r"\)", Punctuation, "#pop"),
            (r"(let)", Keyword.Declaration),
            (r"(in)", Keyword),
            (r"(where)", Keyword),
            (r"\.\.\.|\.\.=|\.\.", Operator),
            (r"(:)", Punctuation),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            include("expressions"),
        ],
        "match_expr": [
            (r"\)", Punctuation),
            (r"\{", Punctuation, ("#pop", "block")),
            include("expressions"),
        ],
        "match_block": [
            (r"\{", Punctuation, "#push"),
            (r"\}", Punctuation, "#pop"),
            include("case_patterns"),
        ],
        "case_patterns": [
            (r"(case)(?=\s+)", Keyword),
            (r"(\|)", Punctuation),
            (r"(=>)", Operator),
            (r"(where)(?=\s+)", Keyword),
            (r"(\.\.\.)", Operator),
            (r"(_)", Name.Variable),
            include("expressions"),
            (r"(\n)", Whitespace),
        ],
        "case_pattern": [
            (r"(=>)", Operator, "#pop"),
            (r"(where)", Keyword),
            (r"(\|)", Punctuation),
            (r"(\.\.\.)", Operator),
            (r"(_)", Name.Variable),
            include("expressions"),
        ],
        "try_resource": [
            (r"\)", Punctuation, "#pop"),
            (r"(=)", Operator),
            (r"(" + _IDENT + r")", Name.Variable),
            include("expressions"),
        ],
        "catch_param": [
            (r"\(", Punctuation),
            (r"\)", Punctuation, "#pop"),
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            (r"(_)", Name.Variable),
            (r"(" + _MACRO_IDENT + r")", Name.Variable),
            (r"(" + _IDENT + r")", Name.Variable),
            (r"(:)", Punctuation),
            include("types"),
            (r"(\|)", Punctuation),
        ],
        "quote_body": [
            (r"\\\(", String.Escape),
            (r"\\\)", String.Escape),
            (r"\\@", String.Escape),
            (r"\\\$", String.Escape),
            (r"\$\{", String.Interpol, "string_interpolation"),
            (r"\$\(", Name.Variable, "macro_interpolation"),
            (r"(" + _MACRO_IDENT + r")", Name.Variable),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(package)(\s+)(" + _DOTTED_IDENT + r")",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword,
                    Whitespace,
                    Keyword.Namespace,
                    Whitespace,
                    Name.Namespace,
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(\$\()",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Variable
                ),
                "macro_interpolation",
            ),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(" + _MACRO_IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Variable
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(" + _IDENT + r")(\s*)(?=[<(])",
                bygroups(
                    Keyword,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Function,
                    Whitespace,
                ),
                "func_params",
            ),
            (
                r"(public|private|protected|internal)(\s+)(macro)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Function
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(func)(\s+)(\$\()",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Variable
                ),
                "macro_interpolation",
            ),
            (
                r"(public|private|protected|internal)(\s+)(func)(\s+)(" + _MACRO_IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Variable
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(func)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Function
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(let|var|const)(\s+)(\$)",
                bygroups(
                    Keyword, Whitespace, Keyword.Declaration, Whitespace, Name.Variable
                ),
            ),
            (
                r"(public|private|protected|internal)(\s+)(let|var|const)(\s+)(" + _IDENT + r")",
                bygroups(Keyword, Whitespace, Keyword.Declaration, Whitespace, Name),
            ),
            (
                r"(sealed|open|abstract)(\s+)(class|interface|struct)(\s+)(" + _IDENT + r")",
                bygroups(
                    Keyword.Declaration,
                    Whitespace,
                    Keyword.Declaration,
                    Whitespace,
                    Name.Class,
                ),
            ),
            (
                r"(macro)(\s+)(package)(\s+)(" + _DOTTED_IDENT + r")",
                bygroups(
                    Keyword, Whitespace, Keyword.Namespace, Whitespace, Name.Namespace
                ),
            ),
            (
                r"(macro)(\s+)(\$\()",
                bygroups(Keyword.Declaration, Whitespace, Name.Variable),
                "macro_interpolation",
            ),
            (
                r"(macro)(\s+)(" + _MACRO_IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name.Variable),
            ),
            (
                r"(macro)(\s+)(" + _IDENT + r")(\s*)(?=[<(])",
                bygroups(Keyword.Declaration, Whitespace, Name.Function, Whitespace),
                "func_params",
            ),
            (
                r"(macro)(\s+)(" + _IDENT + r")",
                bygroups(Keyword.Declaration, Whitespace, Name.Function),
            ),
            (r"\{", Punctuation, "#push"),
            (r"\}", Punctuation, "#pop"),
            (r"\(", Punctuation, "#push"),
            (r"\)", Punctuation, "#pop"),
            include("expressions"),
        ],
        "expressions": [
            (r"[^\S\n]+", Whitespace),
            (r"\n", Whitespace),
            (r"//[^\n]*", Comment.Single),
            (r"/\*", _multiline_comment_callback),
            include("annotations"),
            include("expressions_early"),
            include("expressions_late"),
        ],
        "expressions_early": [
            (r"\{", Punctuation, "block"),
            (r"\(", Punctuation, "paren_expr"),
            (r"\[", Punctuation, "index_expr"),
            (r"[}\]\)]", Punctuation, "#pop"),
            (r"[,;]", Punctuation),
            include("strings"),
            include("literals"),
            include("operators"),
            (r"(:)", Punctuation),
            (
                r"(" + _IDENT_UPPER + r")(\.)",
                bygroups(Name.Class, Operator),
                "member_access",
            ),
            (r'J"', String, "jstring"),
            include("types_no_nullable"),
        ],
        "expressions_late": [
            (r"quote\b", Keyword, "quote_body"),
            (
                r"(" + _IDENT_LOWER + r")(\.)",
                bygroups(Name.Variable, Operator),
                "member_access",
            ),
            include("identifiers"),
        ],
        "expressions_unreserved": [
            (
                _UNRESERVED_IDENT_START + r"(" + _IDENT_LOWER + r")(\.)",
                bygroups(Name.Variable, Operator),
                "member_access",
            ),
            (r"(`" + _IDENT + r"`)", Name.Variable),
            (
                _UNRESERVED_IDENT_START + r"(" + _IDENT + r")(!)(:)",
                bygroups(Name.Variable, Operator, Punctuation),
            ),
            (
                _UNRESERVED_IDENT_START + r"(" + _IDENT + r")(!)",
                bygroups(Name.Variable, Operator),
            ),
            (r"(" + _MACRO_IDENT + r")", Name.Variable),
            (r"(\$\()", bygroups(Name.Variable), "macro_interpolation"),
            (
                _UNRESERVED_IDENT_START + r"(" + _IDENT + r")(\()",
                bygroups(Name.Function, Punctuation),
                "paren_expr",
            ),
            (_UNRESERVED_IDENT_START + _IDENT_LOWER, Name.Variable),
        ],
        "member_access": [
            include("strings"),
            include("literals"),
            (r"\$\(", Name.Variable, "macro_interpolation"),
            (r"(" + _MACRO_IDENT + r")", Name.Variable, "#pop"),
            (
                r"(" + _IDENT + r")(\()",
                bygroups(Name.Attribute, Punctuation),
                ("#pop", "paren_expr"),
            ),
            (r"(" + _IDENT + r")(\.)", bygroups(Name.Attribute, Operator)),
            (r"(" + _IDENT + r")", Name.Attribute, "#pop"),
            (r"\(", Punctuation, "#pop"),
            (r"\[", Punctuation, "#pop"),
            (r"\]", Punctuation, "#pop"),
            (r"\)", Punctuation, "#pop"),
            (r",", Punctuation, "#pop"),
            (r";", Punctuation, "#pop"),
            (r"(:)", Punctuation, "#pop"),
            (r"\n", Whitespace, "#pop"),
            (r"[^\S\n]+", Whitespace),
            include("operators"),
        ],
        "member_after_dot": [
            include("strings"),
            include("literals"),
            (r"\$\(", Name.Variable, "macro_interpolation"),
            (r"(" + _MACRO_IDENT + r")", Name.Variable, "#pop"),
            (
                r"(" + _IDENT + r")(\()",
                bygroups(Name.Attribute, Punctuation),
                ("#pop", "paren_expr"),
            ),
            (r"(" + _IDENT + r")(\.)", bygroups(Name.Attribute, Operator)),
            (r"(" + _IDENT + r")", Name.Attribute, "#pop"),
            (r"\(", Punctuation, "#pop"),
            (r"\[", Punctuation, "#pop"),
            (r"\]", Punctuation, "#pop"),
            (r"\)", Punctuation, "#pop"),
            (r",", Punctuation, "#pop"),
            (r";", Punctuation, "#pop"),
            (r"(:)", Punctuation, "#pop"),
            (r"\n", Whitespace, "#pop"),
            (r"[^\S\n]+", Whitespace),
            include("operators"),
        ],
        "block": [
            (r"\{", Punctuation, "#push"),
            (r"\}", Punctuation, "#pop"),
            include("root"),
        ],
        "paren_expr": [
            (r"\(", Punctuation, "#push"),
            (r"\)", Punctuation, "#pop"),
            include("expressions"),
        ],
        "index_expr": [
            (r"\[", Punctuation, "#push"),
            (r"\]", Punctuation, "#pop"),
            (r"(\.\.)(=)?", bygroups(Operator, Operator)),
            include("expressions"),
        ],
        "literals": [
            (r"\b(true|false)\b", Keyword.Constant),
            (
                (
                    r"0x[0-9a-fA-F_]*\.[0-9a-fA-F][0-9a-fA-F_]*[pP][+-]?[0-9][0-9_]*"
                    r"|\d[_\d]*\.\d[_\d]*(?:[eE][+-]?\d[_\d]*)?(?:f16|f32|f64)?"
                    r"|\.\d[_\d]*(?:[eE][+-]?\d[_\d]*)?(?:f16|f32|f64)?"
                    r"|\d[_\d]*[eE][+-]?\d[_\d]*(?:f16|f32|f64)?"
                    r"|\d[_\d]*(?:f16|f32|f64)"
                ),
                Number.Float,
            ),
            (
                r"(\d[_\d]*)(i8|i16|i32|i64|u8|u16|u32|u64)",
                bygroups(Number.Integer, Number),
            ),
            (
                r"(0x[0-9a-fA-F][0-9a-fA-F_]*)(i8|i16|i32|i64|u8|u16|u32|u64)?",
                bygroups(Number.Hex, Number),
            ),
            (
                r"(0b[01][01_]*)(i8|i16|i32|i64|u8|u16|u32|u64)?",
                bygroups(Number.Bin, Number),
            ),
            (
                r"(0o[0-7][0-7_]*)(i8|i16|i32|i64|u8|u16|u32|u64)?",
                bygroups(Number.Oct, Number),
            ),
            (r"(\d[_\d]*)", Number.Integer),
            (
                r"b'([^\\']|\\.)*'|r'([^\\']|\\.)*'|'([^\\']|\\.)*'",
                String.Char,
            ),
        ],
        "strings": [
            (r'"""', String, "triple_string"),
            (r"'''", String, "triple_single_string"),
            (r'"', String, "string"),
            (r"(#+['\"])", _raw_string_callback),
        ],
        "triple_string": [
            (r'"""', String, "#pop"),
            (r"\$\{", String.Interpol, "string_interpolation"),
            (r'[^$"\\]+', String),
            (r'"', String),
            (r"\$", String),
            (r"\\", String),
        ],
        "triple_single_string": [
            (r"'''", String, "#pop"),
            (r"\$\{", String.Interpol, "string_interpolation"),
            (r"[^$'\\]+", String),
            (r"'", String),
            (r"\$", String),
            (r"\\", String),
        ],
        "string": [
            (r'"', String, "#pop"),
            (r"\$\{", String.Interpol, "string_interpolation"),
            (_STRING_ESCAPE, String.Escape),
            (r'[^\$"\\]+', String),
            (r"\$", String),
            (r"\\", String),
        ],
        "string_interpolation": [
            (r"\}", String.Interpol, "#pop"),
            include("expressions"),
        ],
        "jstring": [
            (r'"', String, "#pop"),
            (r'[^\n"\\]+', String),
            (_STRING_ESCAPE, String.Escape),
            (r"\\", String),
        ],
        "operators": [
            (r"\?\.", Operator, "member_after_dot"),
            (
                (
                    r"\+\+|--|\.\.\.|\.\.=|\.\.|\?\?|\?\[|\?\(|\?\{|\|>|~>|<:|::"
                    r"|!in\b|->|=>|<-|\*\*=|\*=|/=|%=|\+=|-=|<<=|>>=|&=|\|=|\^=|"
                    r"&&=|\|\|=|<<|>>|==|!=|<=|>=|<|>|\|\||&&|!|\*\*|\+|-|\*|/|%"
                    r"|&|\||\^|~|=|\?|\."
                ),
                Operator,
            ),
        ],
        "identifiers": [
            (r"(`" + _IDENT + r"`)", Name.Variable),
            (
                r"(" + _IDENT + r")(!)(:)",
                bygroups(Name.Variable, Operator, Punctuation),
            ),
            (r"(" + _IDENT + r")(!)", bygroups(Name.Variable, Operator)),
            (r"(" + _MACRO_IDENT + r")", Name.Variable),
            (r"(\$\()", bygroups(Name.Variable), "macro_interpolation"),
            (r"\b(this|super)\b", Name.Builtin),
            (
                r"(" + _IDENT + r")(\()",
                bygroups(Name.Function, Punctuation),
                "paren_expr",
            ),
            (_IDENT_LOWER, Name.Variable),
            (_IDENT_UPPER, Name.Class),
        ],
        "macro_interpolation": [
            (r"\)", Punctuation, "#pop"),
            (r"\[", Punctuation, "index_expr"),
            (r"\(", Punctuation, "#push"),
            include("expressions"),
        ],
    }

    def get_tokens_unprocessed(self, text=None, context=None):
        for index, token, value in ExtendedRegexLexer.get_tokens_unprocessed(
            self, text, context
        ):
            if token is Name or token.parent is Name:
                new_token = _KEYWORD_MAP.get(value)
                if new_token and value not in _CONTEXTUAL_KEYWORDS:
                    token = new_token
            yield index, token, value

    def analyse_text(text):
        if not any(pattern.search(text) for pattern in _ANALYSE_GATES):
            return 0.0
        score = 0.3
        for pattern, weight in _ANALYSE_PATTERNS:
            if pattern.search(text):
                score += weight
        if _MACRO_FUNC_PATTERN.search(text):
            score += 0.3
        if '"""' in text:
            score += 0.05
        return min(score, 1.0)
