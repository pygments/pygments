"""
    pygments.lexers.cedar
    ~~~~~~~~~~~~~~~~~~~~~

    Lexer for the Cedar policy language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, words
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Whitespace

__all__ = ['CedarLexer']


class CedarLexer(RegexLexer):
    """
    For Cedar policies.

    For details about the grammar see:
    https://docs.cedarpolicy.com/policies/syntax-grammar.html

    .. versionadded:: 2.22
    """

    name = 'Cedar'
    url = 'https://www.cedarpolicy.com/'
    aliases = ['cedar']
    filenames = ['*.cedar']
    version_added = '2.22'

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            (r'//.*$', Comment.Single),
            (words(('permit', 'forbid'), suffix=r'\b'), Keyword.Declaration),
            (words(('principal', 'action', 'resource'), suffix=r'\b'),
             Keyword.Namespace),
            (words(('when', 'unless', 'if', 'then', 'else', 'in', 'is',
                    'has', 'like'), suffix=r'\b'), Keyword),
            (words(('true', 'false'), suffix=r'\b'), Keyword.Constant),
            (r'\?(principal|resource)\b', Name.Variable.Magic),
            (r'@[A-Za-z_]\w*', Name.Decorator),
            (r'[A-Za-z_]\w*(?=\s*::)', Name.Class),
            (r'::', Operator),
            (r'[A-Za-z_]\w*', Name),
            (r'"', String.Double, 'string'),
            (r'\d+', Number.Integer),
            (r'==|!=|<=|>=|&&|\|\||[-+!<>*]', Operator),
            (r'[(){}\[\],;.]', Punctuation),
        ],
        'string': [
            (r'\\.', String.Escape),
            (r'"', String.Double, '#pop'),
            (r'[^"\\]+', String.Double),
        ],
    }
