"""
    pygments.lexers.moonbit
    ~~~~~~~~~~~~~~~~~~~~~~~

    Lexer for the MoonBit programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, include, words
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

__all__ = ['MoonBitLexer']


class MoonBitLexer(RegexLexer):
    """
    Lexer for the MoonBit programming language.
    """

    name = 'MoonBit'
    url = 'https://www.moonbitlang.com/'
    filenames = ['*.mbt']
    aliases = ['moonbit', 'mbt']
    mimetypes = ['text/x-moonbit']
    version_added = '2.22'

    keywords = words((
        'and', 'as', 'async', 'break', 'catch', 'const', 'continue', 'declare',
        'defer', 'derive', 'else', 'enum', 'enumview', 'extend', 'extenum',
        'extern', 'fn', 'for', 'guard', 'if', 'impl', 'import', 'in', 'is',
        'let', 'letrec', 'lexmatch', 'lexscan', 'loop', 'match', 'mut',
        'nobreak', 'nocancel', 'noraise', 'priv', 'proof_assert', 'proof_let',
        'pub', 'raise', 'readonly', 'return', 'struct', 'suberror', 'test',
        'throw', 'trait', 'try', 'type', 'using', 'where', 'while', 'with',
    ), suffix=r'\b')

    builtin_types = words((
        'Array', 'BigInt', 'Bool', 'Byte', 'Bytes', 'Char', 'Compare',
        'Default', 'Double', 'Eq', 'Error', 'Failure', 'FixedArray', 'Float',
        'FromJson', 'Hash', 'Int', 'Int16', 'Int32', 'Int64', 'Iter', 'Json',
        'Logger', 'Option', 'Result', 'Show', 'String', 'ToJson', 'UInt',
        'UInt16', 'UInt32', 'UInt64', 'Unit',
    ), suffix=r'\b')

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            # comments
            (r'///[^\n]*', String.Doc),
            (r'//[^\n]*', Comment.Single),
            # attributes and multi line strings, raw or with interpolation
            (r'#\|[^\n]*', String),
            (r'\$\|', String, 'multiline-interpolated'),
            (r'#\w+', Name.Decorator),
            # declarations
            (r'\b(impl)(\s+)(\w+)(\s+)(for)(\s+)(\w+)',
             bygroups(Keyword, Whitespace, Name.Class.Ref, Whitespace, Keyword,
                      Whitespace, Name.Class.Ref)),
            (r'\b(fn)(\s+)(\w+)',
             bygroups(Keyword.Declaration, Whitespace, Name.Function)),
            (r'\b(struct|enum|extenum|suberror|trait|type)(\s+)(\w+)',
             bygroups(Keyword.Declaration, Whitespace, Name.Class)),
            (r'\b(let)(\s+)(mut)(\s+)(\w+)',
             bygroups(Keyword.Declaration, Whitespace, Keyword, Whitespace,
                      Name.Variable)),
            (r'\b(let|const)(\s+)(\w+)',
             bygroups(Keyword.Declaration, Whitespace, Name.Variable)),
            # keywords, literals and builtin types
            (keywords, Keyword),
            (r'\b(self|Self)\b', Name.Builtin.Pseudo),
            (r'\b(true|false)\b', Keyword.Constant),
            (builtin_types, Keyword.Type),
            # strings
            (r'b?"', String, 'string'),
            (r"b?'(\\(?:u\{[0-9a-fA-F]+\}|u[0-9a-fA-F]{4}|x[0-9a-fA-F]{2}"
             r"|o[0-7]{3}|.)|[^'\\])'", String.Char),
            # numbers, with the suffix of a 64-bit, unsigned or big integer
            (r'0[xX][0-9a-fA-F_]+(?:UL|[ULN])?', Number.Hex),
            (r'0[oO][0-7_]+(?:UL|[ULN])?', Number.Oct),
            (r'0[bB][01_]+(?:UL|[ULN])?', Number.Bin),
            (r'\d[\d_]*\.[\d_]+([eE][+-]?\d+)?F?', Number.Float),
            (r'\d[\d_]*[eE][+-]?\d+F?', Number.Float),
            (r'\d[\d_]*(?:UL|[ULN])?', Number.Integer),
            # a name from another package
            (r'@[A-Za-z_][\w-]*(?:/[A-Za-z_][\w-]*)*', Name.Namespace),
            # operators and punctuation
            (r'\.\.<|\.\.=|\.\.|->|=>|&&|\|\||\|>|[=!<>+\-*/%&|^~?]=?', Operator),
            (r'[()\[\]{},;:.]', Punctuation),
            # identifiers
            (r'[A-Z][A-Za-z0-9_]*', Name.Class.Ref),
            (r'[a-z_]\w*', Name),
        ],
        'multiline-interpolated': [
            (r'\\\{', String.Interpol, 'interpolation'),
            (r'[^\\\n]+', String),
            (r'\\', String),
            (r'\n', Whitespace, '#pop'),
        ],
        'string': [
            (r'[^"\\]+', String),
            (r'\\[nrtbf"\'/\\]', String.Escape),
            (r'\\x[0-9a-fA-F]{2}', String.Escape),
            (r'\\u\{[0-9a-fA-F]+\}', String.Escape),
            (r'\\u[0-9a-fA-F]{4}', String.Escape),
            (r'\\o[0-7]{3}', String.Escape),
            (r'\\\{', String.Interpol, 'interpolation'),
            (r'"', String, '#pop'),
        ],
        'interpolation': [
            (r'\{', String.Interpol, '#push'),
            (r'\}', String.Interpol, '#pop'),
            include('root'),
        ],
    }
