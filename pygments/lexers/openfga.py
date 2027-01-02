"""
    pygments.lexers.openfga
    ~~~~~~~~~~~~~~~~~~~~~~~

    Lexer for the OpenFGA configuration DSL.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, words, bygroups
from pygments.token import (
    Comment,
    Keyword,
    Name,
    Number,
    Operator,
    Punctuation,
    String,
    Whitespace,
)

__all__ = ["OpenFgaLexer"]


class OpenFgaLexer(RegexLexer):
    """
    For OpenFGA configuration DSL files.
    """

    name = "OpenFGA"
    url = "https://openfga.dev/docs/configuration-language"
    filenames = ["*.fga"]
    aliases = ["openfga", "fga"]
    mimetypes = ["text/x-openfga"]
    version_added = "2.22"

    structural_keywords = (
        "model",
        "schema",
        "module",
        "type",
        "extend",
        "relations",
        "relation",
        "define",
        "condition",
    )

    logical_keywords = ("and", "or", "from", "with")

    type_keywords = (
        "map",
        "list",
        "bool",
        "string",
        "int",
        "uint",
        "double",
        "duration",
        "timestamp",
        "ipaddress",
    )

    constants = ("true", "false", "null")

    # a keyword is not part of a name such as ``list-all`` or ``from.x``
    _kw = dict(prefix=r"(?<![\w.-])", suffix=r"(?![\w.-])")

    tokens = {
        "root": [
            (r"\s+", Whitespace),
            (r"//.*", Comment.Single),
            (r"(?<![A-Za-z0-9_./:-])#.*", Comment.Single),
            (
                r"(define|condition)(\s+)([A-Za-z_][\w.-]*)",
                bygroups(Keyword, Whitespace, Name.Function),
            ),
            (r"(?<![\w.-])but\s+not(?![\w.-])", Operator.Word),
            (words(structural_keywords + logical_keywords, **_kw), Keyword),
            (words(type_keywords, **_kw), Keyword.Type),
            (words(constants, **_kw), Keyword.Constant),
            (words(("in",), **_kw), Operator.Word),
            (r"==|!=|<=|>=|\|\||&&", Operator),
            (r"[+\-*/%!?]", Operator),
            (r"[:.,#\[\](){}<>]", Punctuation),
            (r"0x[0-9a-fA-F]+[uU]?", Number.Hex),
            (r"(?:(?:\d+\.\d+)|(?:\.\d+))(?:[eE][+-]?\d+)?[uU]?", Number.Float),
            (r"\d+(?:[eE][+-]?\d+)?[uU]?", Number.Integer),
            # A quote after a backslash does not start a string, and a string
            # without its closing quote ends with the line or the text, so
            # that no rule scans over the text that follows it.
            (r'(?s)(?<!\\)(?:[bB][rR]?|[rR][bB]?)?"""(?:\\.|[^\\])*?(?:"""|\Z)',
             String.Double),
            (r"(?s)(?<!\\)(?:[bB][rR]?|[rR][bB]?)?'''(?:\\.|[^\\])*?(?:'''|\Z)",
             String.Single),
            (r'(?<!\\)(?:[bB][rR]?|[rR][bB]?)?"(?:[^"\\\n]|\\.)*(?:"|(?=\n)|\Z)',
             String.Double),
            (r"(?<!\\)(?:[bB][rR]?|[rR][bB]?)?'(?:[^'\\\n]|\\.)*(?:'|(?=\n)|\Z)",
             String.Single),
            (r"[A-Za-z_][\w.-]*(?::(?!\s)[A-Za-z0-9_*.-]+)+", Name),
            (r"[A-Za-z_][A-Za-z0-9_.-]*(?:[/.-][A-Za-z0-9_.-]+)*", Name),
        ]
    }
