"""
    pygments.lexers.bicep
    ~~~~~~~~~~~~~~~~~~~~~

    Lexer for Bicep, the language of Azure Resource Manager templates.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, include, words
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Whitespace

__all__ = ['BicepLexer']


class BicepLexer(RegexLexer):
    """
    Lexer for Bicep files (``.bicep``) and parameter files (``.bicepparam``).
    """
    name = 'Bicep'
    url = 'https://learn.microsoft.com/azure/azure-resource-manager/bicep/'
    aliases = ['bicep', 'bicepparam']
    filenames = ['*.bicep', '*.bicepparam']
    version_added = '2.22'

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            (r'//[^\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment'),
            (r"'''", String, 'multiline-string'),
            (r"'", String, 'string'),
            (r'@[A-Za-z_]\w*', Name.Decorator),
            (words(('resource', 'module', 'param', 'var', 'output',
                    'targetScope', 'metadata', 'type', 'func', 'import',
                    'using', 'extends', 'assert', 'existing', 'if', 'for',
                    'in', 'as', 'with', 'from'), suffix=r'\b'),
             Keyword),
            (words(('string', 'int', 'bool', 'object', 'array'),
                   suffix=r'\b'), Keyword.Type),
            (words(('true', 'false', 'null'), suffix=r'\b'), Keyword.Constant),
            (r'[A-Za-z_]\w*(?=\s*\()', Name.Function),
            (r'[A-Za-z_]\w*', Name),
            (r'\d+', Number.Integer),
            (r'==|!=|=~|!~|>=|<=|&&|\|\||\?\?|=>|\.\.\.|\?\.|::', Operator),
            (r'[+\-*/%<>!?=]', Operator),
            (r'[;:{}()\[\],.]', Punctuation),
        ],
        # An unterminated comment ends with the text.
        'comment': [
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[^*]+', Comment.Multiline),
            (r'\*', Comment.Multiline),
        ],
        # A string cannot span lines, so an unterminated one ends with its line.
        'string': [
            (r"'", String, '#pop'),
            (r'\n', Whitespace, '#pop'),
            (r'\$\{', String.Interpol, 'interpolation'),
            (r'\\(?:u\{[0-9a-fA-F]+\}|.)', String.Escape),
            (r"[^'\\$\n]+", String),
            (r'[\\$]', String),
        ],
        'multiline-string': [
            (r"'''", String, '#pop'),
            (r"[^']+", String),
            (r"'", String),
        ],
        'interpolation': [
            (r'\}', String.Interpol, '#pop'),
            (r'\{', Punctuation, 'braces'),
            include('root'),
        ],
        'braces': [
            (r'\}', Punctuation, '#pop'),
            (r'\{', Punctuation, '#push'),
            include('root'),
        ],
    }
