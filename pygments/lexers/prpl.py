"""
    pygments.lexers.prpl
    ~~~~~~~~~~~~~~~~~~~~

    Lexer for the PRPL programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, include, words
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Whitespace

__all__ = ['PrplLexer']


class PrplLexer(RegexLexer):
    """
    For PRPL source code.
    """

    name = 'PRPL'
    url = 'https://prpl.sndv.xyz'
    aliases = ['prpl']
    filenames = ['*.prpl']
    mimetypes = ['text/x-prpl']
    version_added = ''

    tokens = {
        'comments': [
            (r'///[^\n]*', String.Doc),
            (r'//[^\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment_block'),
        ],
        'comment_block': [
            (r'[^*/]+', Comment.Multiline),
            (r'/\*', Comment.Multiline, '#push'),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[*/]', Comment.Multiline),
        ],
        'string': [
            (r'`', String, '#pop'),
            (r'\\(?:u\{[0-9a-fA-F]+\}|.)', String.Escape),
            (r'\{', String.Interpol, 'interp'),
            (r'[^`\\{]+', String),
            (r'\\', String),
        ],
        'interp': [
            (r'\}', String.Interpol, '#pop'),
            (r'\{', Punctuation, 'nested_brace'),
            include('expr'),
        ],
        'nested_brace': [
            (r'\}', Punctuation, '#pop'),
            (r'\{', Punctuation, '#push'),
            include('expr'),
        ],
        'expr': [
            (r'\s+', Whitespace),
            include('comments'),
            (r'@[a-zA-Z_][a-zA-Z0-9_]*', Name.Decorator),
            (r'`', String, 'string'),

            # Numbers (including optional decimal suffix and dimensional units)
            (r'\b0[xX][0-9a-fA-F_]+\b', Number.Hex),
            (r'\b0[bB][01_]+\b', Number.Bin),
            (r'\b0[oO][0-7_]+\b', Number.Oct),
            (r'\b[0-9][0-9_]*\.[0-9][0-9_]*(?:[eE][+-]?[0-9]+)?[dD]?'
             r'(?:<[a-zA-Z0-9_/*^+-]+>)?', Number.Float),
            (r'\b[0-9][0-9_]*[dD]?(?:<[a-zA-Z0-9_/*^+-]+>)?', Number.Integer),

            # Declarations with named targets
            (r'\b(fn)(\s+)([a-zA-Z_][a-zA-Z0-9_]*)',
             bygroups(Keyword.Declaration, Whitespace, Name.Function)),
            (r'\b(struct|enum|type)(\s+)([a-zA-Z_][a-zA-Z0-9_]*)',
             bygroups(Keyword.Declaration, Whitespace, Name.Class)),

            # Keywords
            (words(('use', 'export'), prefix=r'\b', suffix=r'\b'),
             Keyword.Namespace),
            (words((
                'type', 'struct', 'enum', 'fn', 'extern', 'const', 'let',
                'mut', 'cap', 'contract',
            ), prefix=r'\b', suffix=r'\b'), Keyword.Declaration),
            (words(('true', 'false', 'null'), prefix=r'\b', suffix=r'\b'),
             Keyword.Constant),
            (words((
                'if', 'else', 'is', 'for', 'in', 'while', 'match', 'return',
                'yield', 'defer', 'skip', 'stop', 'exit', 'assert', 'or',
                'as', 'xor', 'test', 'prove', 'proof',
            ), prefix=r'\b', suffix=r'\b'), Keyword),

            # Primitive types and PascalCase type names
            (words((
                'int', 'float', 'text', 'bool', 'void', 'u64', 'Data',
                'Ring', 'Board',
            ), prefix=r'\b', suffix=r'\b'), Keyword.Type),
            (r'\b[A-Z][a-zA-Z0-9_]*\b', Name.Class),

            # Operators and punctuation
            (r'\|>|=>|\.\.\.|\.\.=|\.\.|<<<|>>>|<<|>>|==|!=|<=|>=|&&|\|\|'
             r'|\+=|-=|\*=|/=|[+\-*/%^=<>!?:~&|]', Operator),
            (r'[()\[\]{}.,;]', Punctuation),

            # Identifiers
            (r'[a-zA-Z_][a-zA-Z0-9_]*', Name),
        ],
        'root': [
            include('expr'),
        ],
    }
