"""
    pygments.lexers.fid
    ~~~~~~~~~~~~~~~~~~~

    Lexer for the Fid programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, words, bygroups, include, default
from pygments.token import Comment, Operator, Keyword, Name, String, \
    Number, Punctuation, Whitespace

__all__ = ['FidLexer']


class FidLexer(RegexLexer):
    """
    Lexer for Fid source code (*.fd).
    """

    name = 'Fid'
    url = 'https://fid-lang.org'
    aliases = ['fid', 'fides']
    filenames = ['*.fd']
    mimetypes = ['text/x-fid']
    version_added = '2.22'

    tokens = {
        'root': [
            (r'\s+', Whitespace),

            (r'//[/!].*$', Comment.Preproc),
            (r'//.*$', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment'),

            (r'@\w+(?:-\w+)*', Name.Decorator),

            (r'f"', String.Interpol, 'interp_string'),
            (r'r#"', String, 'raw_string_hash'),
            (r'r"', String, 'raw_string'),
            (r'"', String, 'string'),
            (r"'(\\.|\\x[0-9a-fA-F]{2}|\\u\{[0-9a-fA-F]+\}|[^'\\])'", String.Char),

            (r'0[xX][0-9a-fA-F]+|0[bB][01]+|0[oO][0-7]+', Number.Hex),
            (r'\d[\d_]*\.\d[\d_]*([eE][+-]?\d+)?', Number.Float),
            (r'\d[\d_]*', Number.Integer),

            (r'!\s*[A-Z]\w*', Keyword),

            (r'\bfn\b(?=\s+[a-z_]\w*)', Keyword, 'funcname'),
            (r'\bfn\b', Keyword.Type),

            (words((
                'if', 'else', 'match', 'for', 'while', 'loop', 'break',
                'continue', 'return', 'in', 'defer', 'handle', 'do', 'with',
                'try', 'spawn', 'await', 'yield', 'guard', 'resume', 'select',
                'region', 'sandbox', 'txn', 'query', 'grad', 'backward',
            ), prefix=r'\b', suffix=r'\b'), Keyword),

            (words((
                'val', 'var', 'const', 'type', 'struct', 'enum', 'impl',
                'cap', 'module', 'static', 'extern', 'layer', 'model',
                'component', 'system', 'state', 'on',
            ), prefix=r'\b', suffix=r'\b'), Keyword.Type),

            (words((
                'pub', 'mut', 'dyn', 'async', 'comptime', 'interrupt',
                'unsafe', 'persist', 'given', 'ensure', 'where', 'move',
            ), prefix=r'\b', suffix=r'\b'), Keyword.Declaration),

            (words(('use', 'as', 'is', 'include', 'link'),
                   prefix=r'\b', suffix=r'\b'), Keyword),

            (r'\b(true|false)\b', Keyword.Constant),
            (r'\bself\b', Name.Builtin),

            (words((
                'i8', 'i16', 'i32', 'i64', 'i128',
                'u8', 'u16', 'u32', 'u64', 'u128',
                'f32', 'f64', 'bool', 'str', 'void', 'q8', 'q4',
            ), prefix=r'\b', suffix=r'\b'), Keyword.Type),

            (r'\b[A-Z]\w*\b', Name.Class),
            (r'\b[a-z_]\w*(?=\s*\()', Name.Function),

            (r'->|=>|::|\.\.=|\.\.|\?\?|\?\.|\|>|~>|&&|\|\||==|!=|<=|>=|<<=|>>=|[-+*/%&|^]=|<<|>>', Operator),
            (r'[-+*/%=<>!&|^~?]', Operator),
            (r'[{}()\[\].,;:#]', Punctuation),
            (r'\w+', Name),
        ],
        'funcname': [
            (r'\s+', Whitespace),
            (r'[a-z_]\w*', Name.Function, '#pop'),
            default('#pop'),
        ],
        'comment': [
            (r'[^*/]+', Comment.Multiline),
            (r'/\*', Comment.Multiline, '#push'),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[*/]', Comment.Multiline),
        ],
        'string': [
            (r'\\(x[0-9a-fA-F]{2}|u\{[0-9a-fA-F]+\}|.)', String.Escape),
            (r'"', String, '#pop'),
            (r'[^"\\\n]+', String),
            (r'\\', String.Escape),
            (r'\n', String),
        ],
        'interp_string': [
            (r'\\(x[0-9a-fA-F]{2}|u\{[0-9a-fA-F]+\}|.)', String.Escape),
            (r'\{', String.Interpol, 'interp'),
            (r'"', String, '#pop'),
            (r'[^"{\\\n]+', String),
            (r'\\', String.Escape),
            (r'\n', String),
        ],
        'interp': [
            (r'\}', String.Interpol, '#pop'),
            include('root'),
        ],
        'raw_string': [
            (r'"', String, '#pop'),
            (r'[^"\n]+', String),
            (r'\n', String),
        ],
        'raw_string_hash': [
            (r'"#', String, '#pop'),
            (r'[^"\n]+', String),
            (r'\n', String),
        ],
    }
