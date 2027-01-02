"""
    pygments.lexers.pony
    ~~~~~~~~~~~~~~~~~~~~

    Lexers for Pony and related languages.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, default, include, words
from pygments.token import Text, Comment, Operator, Keyword, Name, String, \
    Number, Punctuation

__all__ = ['PonyLexer']


class PonyLexer(RegexLexer):
    """
    For Pony source code.
    """

    name = 'Pony'
    aliases = ['pony']
    filenames = ['*.pony']
    url = 'https://www.ponylang.io'
    version_added = '2.4'

    _identifier_end = r"(?![\w'])"
    # A character literal is on one line, and at most 16 characters long, so
    # that a quote without a closing quote does not scan the whole text.
    _char = r"'(?:[^'\\\n]|\\.){1,16}'"

    tokens = {
        'whitespace-and-comments': [
            (r'\n', Text),
            (r'[^\S\n]+', Text),
            (r'//.*\n?', Comment.Single),
            (r'/\*', Comment.Multiline, 'nested_comment'),
        ],
        'annotation-start': [
            (r'\\', Punctuation, 'annotation'),
        ],
        'root': [
            include('whitespace-and-comments'),
            include('annotation-start'),
            (r'"""[\s\S]*?"{3,}', String.Doc),
            (r'"', String, 'string'),
            (_char, String.Char),
            (r'=>|[]{}:().~;,|&!^?[@]', Punctuation),
            (words((
                'addressof', 'and', 'as', 'consume', 'digestof', 'is', 'isnt',
                'not', 'or'),
                suffix=_identifier_end),
             Operator.Word),
            (r'!=|==|<<|>>|[-+/*%=<>]', Operator),
            (words((
                'box', 'break', 'compile_error', 'compile_intrinsic',
                'continue', 'do', 'else', 'elseif', 'embed', 'end', 'error',
                'for', 'if', 'ifdef', 'in', 'iso', 'lambda', 'let', 'match',
                'object', 'recover', 'ref', 'repeat', 'return', 'tag', 'then',
                'this', 'trn', 'try', 'until', 'use', 'var', 'val', 'where',
                'while', 'with', '#alias', '#any', '#read', '#send', '#share'),
                suffix=_identifier_end),
             Keyword),
            (words(('actor', 'class', 'struct', 'primitive', 'interface',
                    'trait', 'type'), suffix=_identifier_end), Keyword, 'typename'),
            (words(('new', 'fun', 'be'), suffix=_identifier_end), Keyword, 'methodname'),
            (words((
                'I8', 'U8', 'I16', 'U16', 'I32', 'U32', 'I64', 'U64', 'I128',
                'U128', 'ILong', 'ULong', 'ISize', 'USize', 'F32', 'F64',
                'Bool', 'Pointer', 'None', 'Any', 'Array', 'String',
                'Iterator'),
                suffix=_identifier_end),
             Name.Builtin.Type),
            (r"_?[A-Z][\w']*", Name.Type),
            (r'(\d+\.\d*|\.\d+|\d+)[eE][+-]?\d+', Number.Float),
            (r'0x[0-9a-fA-F]+', Number.Hex),
            (r'\d+', Number.Integer),
            (r'(true|false)' + _identifier_end, Name.Builtin),
            (r"[a-z_][\w']*", Name)
        ],
        'declaration-prefix': [
            include('whitespace-and-comments'),
            include('annotation-start'),
            (r'@', Punctuation),
            (words(('iso', 'trn', 'ref', 'val', 'box', 'tag'),
                   suffix=_identifier_end), Keyword),
        ],
        'typename': [
            include('declaration-prefix'),
            (r"_?[A-Z][\w']*", Name.Class, '#pop'),
            default('#pop'),
        ],
        'methodname': [
            include('declaration-prefix'),
            (r"_?[a-z][\w']*", Name.Function, '#pop'),
            default('#pop'),
        ],
        'annotation': [
            include('whitespace-and-comments'),
            (r"[a-zA-Z_][\w']*", Name.Decorator, ('#pop', 'annotation-tail')),
            default('#pop:2'),
        ],
        'annotation-tail': [
            include('whitespace-and-comments'),
            (r'\\', Punctuation, '#pop'),
            (r',', Punctuation, ('#pop', 'annotation')),
            (r'\(', Punctuation, 'annotation-args'),
            default('#pop:2'),
        ],
        # the argument of an annotation is an integer or a list of names
        'annotation-args': [
            include('whitespace-and-comments'),
            (r'0[xX][\da-fA-F_]+', Number.Hex),
            (r'0[bB][01_]+', Number.Bin),
            (r'\d[\d_]*', Number.Integer),
            (r"[a-zA-Z_][\w']*", Name),
            (r',', Punctuation),
            (r'\)', Punctuation, '#pop'),
            default('#pop:3'),
        ],
        'nested_comment': [
            (r'[^*/]+', Comment.Multiline),
            (r'/\*', Comment.Multiline, '#push'),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[*/]', Comment.Multiline)
        ],
        'string': [
            (r'"', String, '#pop'),
            (r'\\.', String),
            (r'[^\\"]+', String)
        ]
    }
