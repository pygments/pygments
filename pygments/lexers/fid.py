"""
    pygments.lexers.fid
    ~~~~~~~~~~~~~~~~~~~

    Lexer for the Fid (Fides) language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, words, bygroups, include, default
from pygments.token import Comment, Operator, Keyword, Name, String, \
    Number, Punctuation, Whitespace, Generic

__all__ = ['FidLexer']


class FidLexer(RegexLexer):
    """
    Lexer for the Fid (Fides) language.

    Fides is a self-hosted systems programming language with ownership,
    borrow checking, effects and capability-based sandboxing.
    """
    name = 'Fid'
    url = 'https://github.com/pledgeandgrow/fid'
    aliases = ['fid', 'fides']
    filenames = ['*.fd', '*.fides']
    mimetypes = ['text/x-fid', 'text/x-fides']
    version_added = '2.22'
    _example = 'fid/example.fd'

    keywords = (
        words((
            'as', 'async', 'await', 'backward', 'break', 'cap', 'comptime',
            'const', 'continue', 'defer', 'do', 'dyn', 'else', 'ensure',
            'enum', 'extern', 'fn', 'for', 'given', 'grad', 'guard',
            'handle',
            'if', 'impl', 'in', 'interrupt', 'is', 'kernel', 'layer',
            'loop', 'match', 'model', 'module', 'move', 'mut', 'on',
            'persist', 'pub', 'query', 'region', 'resume', 'return',
            'sandbox', 'select', 'spawn', 'state', 'static', 'struct',
            'system', 'try', 'txn', 'type', 'unsafe', 'use', 'val', 'var',
            'void', 'where', 'while', 'with', 'yield',
        ), suffix=r'\b'),
        Keyword,
    )

    builtins = (
        words((
            'print', 'println', 'print_int', 'print_float', 'print_str',
            'assert', 'assert_eq',
        ), suffix=r'\b'),
        Name.Builtin,
    )

    types = (
        words((
            'bool', 'str', 'void',
            'i8', 'i16', 'i32', 'i64', 'i128', 'isize',
            'u8', 'u16', 'u32', 'u64', 'u128', 'usize',
            'f32', 'f64',
        ), suffix=r'\b'),
        Keyword.Type,
    )

    constants = (
        words(('true', 'false'), suffix=r'\b'),
        Keyword.Constant,
    )

    tokens = {
        'root': [
            (r'\n', Whitespace),
            (r'\s+', Whitespace),

            # Comments
            (r'//[^\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment'),

            # Capability lists: `use m with { IO, FS }`
            (r'(\bwith)(\s*)(\{)', bygroups(Keyword, Whitespace, Punctuation),
             'capabilities'),

            # Annotations: @safety - critical, @shape(Emb)
            (r'@[a-zA-Z_]\w*', Name.Decorator),

            # f-strings with {expr} interpolation
            (r'f"', String, 'fstring'),
            # raw strings r"...", r#"..."#, r##"..."##
            (r'r##"', String, 'rawstring2'),
            (r'r#"', String, 'rawstring1'),
            (r'r"', String, 'rawstring0'),
            (r'"', String, 'string'),

            # Numbers
            (r'0x[\da-fA-F_]+(?:\.[\da-fA-F_pP+-]*)?', Number.Hex),
            (r'0b[01_]+', Number.Bin),
            (r'0o[0-7_]+', Number.Oct),
            (r'(?:\d[\d_]*(?:\.[\d_]*)?|\.\d[\d_]*)(?:[eE][+-]?\d+)?',
             Number),

            # Character literal
            (r"'(?:\\.|[^'\\\n])'", String.Char),

            # Lifetimes: 'a, 'static
            (r"'[a-zA-Z_]\w*", Name.Label),

            # Type names and module paths: Vec, Option::Some, a::B
            (r'\b[A-Z]\w*(?:::\w+)*', Name.Class),

            # Keywords, builtins, types, constants
            keywords, builtins, types, constants,

            # Identifiers
            (r'[a-zA-Z_]\w*', Name),

            # Operators and punctuation
            (r'->|=>|==|!=|<=|>=|&&|\|\||<<|>>|\+=|-=|\*=|/=|%=|&=|\|=|\^=|\.\.=|\.\.|::',
             Operator),
            (r'[+\-*/%&|^!~<>=]', Operator),
            (r'[{}\[\]();,.:]', Punctuation),
        ],

        'capabilities': [
            (r'\}', Punctuation, '#pop'),
            (r'\s+', Whitespace),
            (r'[A-Z]\w*', Name.Constant),
            (r'\w+', Name),
            (r',', Punctuation),
            (r'[+\-*/%&|^!~<>=]', Operator),
        ],

        'comment': [
            (r'[^/*]+', Comment.Multiline),
            (r'/\*', Comment.Multiline, '#push'),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[/*]', Comment.Multiline),
        ],

        'string': [
            (r'\\.', String.Escape),
            (r'"', String, '#pop'),
            (r'[^"\\\n]+', String),
        ],

        'rawstring0': [
            (r'"', String, '#pop'),
            (r'[^"\n]+', String),
        ],

        'rawstring1': [
            (r'"#', String, '#pop'),
            (r'"(?!#)', String),
            (r'[^"\n]+', String),
        ],

        'rawstring2': [
            (r'"##', String, '#pop'),
            (r'"(?!##)', String),
            (r'[^"\n]+', String),
        ],

        'fstring': [
            (r'\\.', String.Escape),
            (r'"', String, '#pop'),
            (r'\{', String.Interpol, 'interp'),
            (r'[^"{\\\n]+', String),
            (r'[{}]', String),
        ],

        'interp': [
            (r'\}', String.Interpol, '#pop'),
            include('root'),
        ],
    }
