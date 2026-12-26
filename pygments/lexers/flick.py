"""
    pygments.lexers.flick
    ~~~~~~~~~~~~~~~~~~~~~

    Lexer for the Flick programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, include, words
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Text, Whitespace

__all__ = ['FlickLexer']


class FlickLexer(RegexLexer):
    """
    For Flick source code.
    """

    name = 'Flick'
    url = 'https://flick-lang.dev/'
    aliases = ['flick']
    filenames = ['*.fl']
    mimetypes = ['text/x-flick']
    version_added = '2.22'

    # `defer`, `while`, `suite`, `linear` and the like are only keywords in
    # the position that gives them meaning; elsewhere they name things, but a
    # highlighter cannot tell the two apart without a parser.
    keywords = (
        'as', 'assert', 'await', 'break', 'catch', 'class', 'component',
        'continue', 'defer', 'deriving', 'do', 'echo', 'else', 'errdefer',
        'error', 'exposing', 'fn', 'for', 'forall', 'foreign', 'from', 'fun',
        'if', 'ignore', 'import', 'in', 'instance', 'kind', 'lazy', 'let',
        'loop', 'match', 'module', 'mut', 'none', 'not', 'opaque', 'orelse',
        'plugin', 'private', 'proof', 'provide', 'pub', 'rec', 'refined',
        'result', 'ret', 'scope', 'server', 'service', 'task', 'then', 'todo',
        'try', 'type', 'ui', 'use', 'when', 'where', 'while', 'with', 'yield',
        'always', 'atomic', 'affine', 'async', 'blocked', 'concurrent',
        'effect', 'global', 'inline', 'law', 'linear', 'never', 'parallel',
        'pure', 'shared', 'suite', 'sync', 'test', 'timeout', 'unboxed',
        'untagged', 'before_all', 'before_each', 'after_all', 'after_each',
        'fixture',
    )

    operators = (
        '\\.\\.\\.', '\\.\\.<', '\\.\\.', '\\.', '->', '<-', '=>', '==',
        '\\|>', '<\\|', '>>', '<<', '\\|\\|', '&&', '!=', '<=', '>=',
        '\\+\\+=', '\\+=', '-=', '\\*=', '/=', '%=', '\\+\\+', '\\*\\*',
        '!', '=', '\\|', '<', '>', '\\+', '-', '\\*', '/', '%', '\\^',
        '\\?', '~', ',', ';', ':',
    )
    operators_re = '|'.join(operators)

    tokens = {
        'root': [
            (r'\n', Whitespace),
            (r'[^\S\n]+', Whitespace),

            # Comments: `///` documents, `////` and `//` do not.
            (r'////[^\n]*', Comment.Single),
            (r'///[^/\n][^\n]*|///', Comment.Special),
            (r'//[^\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'blockcomment'),

            # Strings: raw `r"..."`/`r#"..."#`, multiline `"""..."""`,
            # and regular strings with escapes and `\{...}` holes.
            (r'(?s)r(#*)".*?"\1', String),
            (r'(?s)""".*?"""', String),
            (r'"', String, 'string'),

            # A type-level Char, then a label such as `'name`.
            (r"'(?:[^'\\\n]|\\.)'", String.Char),
            (r"'[a-z_][A-Za-z0-9_]*", Name.Label),

            # Numbers, with the optional width and `n` suffixes.
            (r'0[xX][0-9a-fA-F_]+(?:n|[iu](?:8|16|32|64))?', Number.Hex),
            (r'0[oO][0-7_]+(?:n|[iu](?:8|16|32|64))?', Number.Oct),
            (r'0[bB][01_]+(?:n|[iu](?:8|16|32|64))?', Number.Bin),
            (r'[0-9][0-9_]*(?:\.[0-9][0-9_]*(?:[eE][+-]?[0-9_]+)?'
             r'|[eE][+-]?[0-9_]+)(?:f32)?', Number.Float),
            (r'[0-9][0-9_]*(?:n|[iu](?:8|16|32|64)|f32)?', Number.Integer),

            # `@native`, `@inline`, `@pkg.rename`
            (r'@[a-z_][A-Za-z0-9_]*(?:\.[a-z_][A-Za-z0-9_]*)?',
             Name.Decorator),

            # `.field`, `Module.name` and the optional step `.?name`
            (r'(\.\?|\.)([a-z_][A-Za-z0-9_]*)',
             bygroups(Operator, Name.Attribute)),

            # Constructors double as the built-in type names.
            (r'[A-Z][A-Za-z0-9_]*', Keyword.Type),

            (words(('true', 'false'), suffix=r'\b'), Keyword.Constant),
            (words(keywords, suffix=r'\b'), Keyword),
            (r'[a-z_][A-Za-z0-9_]*', Name),

            (operators_re, Operator),
            (r'[{}()\[\]]', Punctuation),
            (r'.', Text),
        ],
        'blockcomment': [
            (r'/\*', Comment.Multiline, '#push'),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[^*/]+', Comment.Multiline),
            (r'[*/]', Comment.Multiline),
        ],
        'string': [
            (r'"', String, '#pop'),
            (r'\\u\{[0-9a-fA-F]*\}', String.Escape),
            (r'\\\{', String.Interpol, 'interpolation'),
            (r'\\.', String.Escape),
            (r'[^"\\]+', String),
        ],
        'interpolation': [
            (r'\}', String.Interpol, '#pop'),
            include('root'),
        ],
    }
