"""
    pygments.lexers.nit
    ~~~~~~~~~~~~~~~~~~~

    Lexer for the Nit language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, include, words
from pygments.token import Text, Comment, Operator, Keyword, Name, String, \
    Number, Punctuation

__all__ = ['NitLexer']


class NitLexer(RegexLexer):
    """
    For nit source.
    """

    name = 'Nit'
    url = 'http://nitlanguage.org'
    aliases = ['nit']
    filenames = ['*.nit']
    version_added = '2.0'
    tokens = {
        'root': [
            (r'#[^\n]*$', Comment.Single),
            (r'(class|interface|enum|type)([ \t]+)([A-Z]\w*)',
             bygroups(Keyword, Text, Name.Class)),
            (words((
                'package', 'module', 'import', 'class', 'abstract', 'interface',
                'universal', 'enum', 'end', 'fun', 'type', 'init', 'redef',
                'isa', 'do', 'readable', 'writable', 'var', 'intern', 'extern',
                'public', 'protected', 'private', 'intrude', 'if', 'then',
                'else', 'while', 'loop', 'for', 'in', 'and', 'or', 'not',
                'implies', 'return', 'continue', 'break', 'abort', 'assert',
                'new', 'is', 'once', 'super', 'self', 'true', 'false', 'nullable',
                'null', 'as', 'isset', 'label', '__debug__'), suffix=r'(?=[\r\n\t( ])'),
             Keyword),
            (r'[A-Z]\w*', Name.Class.Ref),
            (r'"""', String, 'long-string'),
            (r"'''", String, 'long-string-alt'),
            (r'"', String, 'string'),
            (r'(\'[^\'\\]\')|(\'\\.\')', String.Char),
            (r'0[xX][0-9A-Fa-f]+', Number.Hex),
            (r'[0-9]*\.[0-9]+', Number.Float),
            (r'[0-9]+', Number.Integer),
            (r'[a-z]\w*', Name),
            (r'_\w+', Name.Variable.Instance),
            (r'==|!=|<==>|>=|>>|>|<=|<<|<|\+|-|=|/|\*|%|\+=|-=|!|@|&|\||\^|~',
             Operator),
            (r'\(|\)|\[|\]|,|\.\.\.|\.\.|\.|::|:', Punctuation),
            (r'`\{', Text, 'extern'),  # Extern blocks won't be Lexed by Nit
            (r'[\r\n\t ]+', Text),
        ],
        # The code in an extern block can have backquotes in it.
        'extern': [
            (r'`\}', Text, '#pop'),
            (r'[^`]+', Text),
            (r'`', Text),
        ],
        # A string has `{expression}` in it, a long string `{{{expression}}}`.
        'string': [
            (r'"', String, '#pop'),
            (r'\{', String, 'interpolation'),
            (r'(?s)\\.', String),
            (r'[^"{\\]+', String),
        ],
        'interpolation': [
            (r'\}', String, '#pop'),
            include('root'),
        ],
        'long-string': [
            # more than three quotes end the string with the last three
            (r'"""+', String, '#pop'),
            (r'""?(?!")', String),
            (r'\{\{\{+', String, 'long-interpolation'),
            (r'\{\{?(?!\{)', String),
            (r'(?s)\\.', String),
            (r'[^"{\\]+', String),
        ],
        'long-interpolation': [
            (r'\}\}\}', String, '#pop'),
            include('root'),
        ],
        'long-string-alt': [
            (r"'''", String, '#pop'),
            (r"''?(?!')", String),
            (r'(?s)\\.', String),
            (r"[^'\\]+", String),
        ],
    }
