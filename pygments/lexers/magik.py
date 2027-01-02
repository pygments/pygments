"""
    pygments.lexers.magik
    ~~~~~~~~~~~~~~~~~~~~~

    Lexer for Magik programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, default

__all__ = ["MagikLexer"]

from pygments.token import (
    Comment,
    Operator,
    Keyword,
    Name,
    String,
    Number,
    Punctuation,
    Whitespace,
    Literal,
)


class MagikLexer(RegexLexer):
    """
    Lexer for Magik source code.
    """

    name = "Magik"
    aliases = ["magik"]
    filenames = ["*.magik"]
    mimetypes = ["text/x-magik"]
    version_added = "2.22"
    url = "https://en.wikipedia.org/wiki/Magik_(programming_language)"

    tokens = {
        "root": [
            # Comments
            (r"##.*$", Comment.Special),
            (r"#.*$", Comment.Single),
            # Whitespace
            (r"\s+", Whitespace),
            # Variables
            (r"(?i)\b(_dynamic|_global|_import|_local|_constant|_class)\b", Keyword),
            # Method
            (r"(?i)\b(_method)([ \t]+)([\w?!]+:[\w?!]+)(\.)([\w?!]+)",
             bygroups(Keyword, Whitespace, Name.Variable.Global, Punctuation, Name.Function)),
            (r"(?i)\b(_method)([ \t]+)([\w?!]+)(\.)([\w?!]+)",
             bygroups(Keyword, Whitespace, Name, Punctuation, Name.Function)),
            (r"(?i)\b(_abstract|_private|_iter|_method|_endmethod)\b", Keyword),
            # Procedure
            (r"(?i)\b_proc\b", Keyword),
            # Block
            (r"(?i)\b_block\b", Keyword),
            # If
            (r"(?i)\b(_if|_then|_elif|_else)\b", Keyword),
            # Loop
            (
                r"(?i)\b(_loop|_for|_over|_while|_finally|_loopbody|_leave|_continue)\b",
                Keyword,
            ),
            # Ends of the constructs above and below that can be used as a value
            (
                r"(?i)\b_end(block|catch|if|lock|loop|proc|protect|try)\b",
                Keyword,
                "operand",
            ),
            # Handling
            (r"(?i)\b(_handling|_default)\b", Keyword),
            # Catch
            (r"(?i)\b_catch\b", Keyword),
            # Throw
            (r"(?i)\b_throw\b", Keyword),
            # Primitive
            (r"(?i)\b_primitive\b", Keyword),
            # Try
            (r"(?i)\b(_try|_when)\b", Keyword),
            # Protect
            (r"(?i)\b(_protect|_locking|_protection)\b", Keyword),
            # Lock
            (r"(?i)\b_lock\b", Keyword),
            # Arguments
            (r"(?i)\b(_gather|_scatter|_allresults|_optional)\b", Keyword),
            # With
            (r"(?i)\b_with\b", Keyword),
            # Built-ins
            (r"(?i)\b_package\b", Name.Builtin),
            (r"(?i)\b_thisthread\b", Name.Builtin, "operand"),
            # Special keywords
            (r"(?i)\b(_self|_super|_clone)\b", Name.Builtin.Pseudo, "operand"),
            # Kleenean
            (r"(?i)\b(_true|_false|_maybe)\b", Literal, "operand"),
            # Unset
            (r"(?i)\b_unset\b", Literal, "operand"),
            # Assignment operators
            (
                r"(?i)(<<|\^<<|_and<<|_andif<<|_or<<|_orif<<|_xor<<|\*\*<<|\*\*\^<<|\*<<|\*\^<<|/<<|/\^<<|_mod<<|_div<<|-<<|-\^<<|\+<<|\+\^<<)",
                Operator,
            ),
            # Return operators
            (r"(?i)(>>|_return\b)", Operator),
            # Relational operators
            (r"(?i)(_isnt\b|_is\b|_cf\b|=|~=|<>|>=|<=|<|>)", Operator),
            # Logical operators
            (r"(?i)\b(_and|_or|_xor|_andif|_orif)\b", Operator),
            # Regex literal: has to end on the same line, an unterminated one
            # takes the rest of the line. A "/" that follows an operand is a
            # division, and is handled in the "operand" state.
            (r"/(?:[^/\\\n]|\\.)*(?:/[qisdlmucx]*)?", String.Regex),
            # Arithmetic operators
            (r"(?i)(\*\*|\*|/|_mod\b|_div\b)", Operator),
            # Unary operators
            (r"(?i)(\+|-|_not\b|~)", Operator),
            # Numbers
            (r"\b\d+\.\d+([eE&][+-]?\d+)?\b", Number.Float, "operand"),
            (r"\b\d+[eE&][+-]?\d+\b", Number.Float, "operand"),
            (r"\b\d+\b", Number.Integer, "operand"),
            (r"\b(?:[2-9]|[1-2]\d|3[0-6])[rR][a-zA-Z0-9]+\b", Number.Integer, "operand"),
            # Symbols
            (r":[\w?!]+", String.Symbol, "operand"),
            # Piped symbols
            (r":\|[^|]*\|", String.Symbol, "operand"),
            # Pragma
            (r"(?i)_pragma.*", String.Doc),
            # Identifiers
            (r"\|[\w?!]+\|", Name.Variable, "operand"),
            (r"![\w?!]+!", Name.Variable, "operand"),
            (r"[\w?!]+:[\w?!]+", Name.Variable.Global, "operand"),
            (r"@[\w?!:]+", Name.Label, "operand"),
            (r"[\w?!]+(?=[ \t]*\()", Name.Function.Call, "operand"),
            (r"[\w?!]+", Name, "operand"),
            # Strings
            (r'(?<!\\)"([^"\\\n]|\\.)*"', String.Double, "operand"),
            (r"(?<!\\)'([^'\\\n]|\\.)*'", String.Single, "operand"),
            # Character literal
            (r"%([a-zA-Z][a-zA-Z0-9_?!]*|.| )", String.Char, "operand"),
            (r"\\", String.Regex),
            # Punctuation
            (r"[\])}|]", Punctuation, "operand"),
            (r"[\[@{(.,;$]", Punctuation),
        ],
        # Directly after an operand, on the same line, a "/" is a division.
        "operand": [
            (r"([^\S\n]*)(/\^<<|/<<|/)", bygroups(Whitespace, Operator), "#pop"),
            default("#pop"),
        ],
    }
