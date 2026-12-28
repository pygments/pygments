"""
    pygments.lexers.blyx
    ~~~~~~~~~~~~~~~~~~~~

    Lexer for the Blyx programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, default, words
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

__all__ = ['BlyxLexer']


class BlyxLexer(RegexLexer):
    """
    For Blyx source code.
    """

    name = 'Blyx'
    url = 'https://www.blyx-lang.space/'
    aliases = ['blyx']
    filenames = ['*.blyx']
    mimetypes = ['text/x-blyx']
    version_added = '2.22'

    _ident = r'[^\W\d]\w*'
    _int_suffix = r'(?:[iu](?:8|16|32|64|128|size))?'
    _float_suffix = r'(?:f(?:16|32|64))?'

    tokens = {
        'root': [
            # Leading Unix shebang (but not an inner attribute `#![...]`).
            (r'#!(?!\[)[^\r\n]*', Comment.Hashbang, 'base'),
            default('base'),
        ],
        'base': [
            (r'\s+', Whitespace),

            # Comments (doc comments, line comments, and nestable block comments)
            (r'//[/!][^\r\n]*', String.Doc),
            (r'//[^\r\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment'),

            # Attributes
            (r'#!?\[', Comment.Preproc, 'attribute'),

            # Declaration keywords with named targets
            (words(('fn', 'task'), suffix=r'\b'), Keyword.Declaration, 'funcname'),
            (words(('struct', 'enum', 'trait', 'actor', 'type'), suffix=r'\b'),
             Keyword.Declaration, 'typename'),
            (r'mod\b', Keyword.Declaration, 'modname'),
            (words(('let', 'const'), suffix=r'\b'), Keyword.Declaration),

            # Constants and self
            (words(('true', 'false', 'null'), suffix=r'\b'), Keyword.Constant),
            (r'self\b', Name.Builtin.Pseudo),

            # Remaining reserved keywords
            (words((
                'as', 'async', 'await', 'break', 'continue', 'dyn', 'else',
                'extern', 'for', 'generate', 'gpu', 'if', 'impl', 'in', 'loop',
                'match', 'move', 'mut', 'orchestrate', 'parallel', 'pub',
                'reason', 'ref', 'return', 'spawn', 'super', 'tensor',
                'unsafe', 'use', 'where', 'while',
            ), suffix=r'\b'), Keyword),

            # Built-in primitive and standard types
            (words((
                'u8', 'u16', 'u32', 'u64', 'u128', 'usize',
                'i8', 'i16', 'i32', 'i64', 'i128', 'isize',
                'f16', 'f32', 'f64',
                'bool', 'char', 'str', 'String', 'vector', 'arglist', 'unit',
            ), suffix=r'\b'), Keyword.Type),

            # Built-in expression macros and general macro calls
            (words(('print', 'println', 'assert', 'assert_eq'), suffix=r'!'),
             Name.Builtin),
            (_ident + r'!', Name.Function.Magic),

            # Character literals
            (r"""'(?:\\(?:['"\\nrt0]|u\{[0-9a-fA-F]{1,6}\})|[^'\\\r\n])'""",
             String.Char),

            # String literals
            (r'"', String, 'string'),

            # Numeric literals
            (r'0[bB][01][01_]*' + _int_suffix, Number.Bin),
            (r'0[oO][0-7][0-7_]*' + _int_suffix, Number.Oct),
            (r'0[xX][0-9a-fA-F][0-9a-fA-F_]*' + _int_suffix, Number.Hex),
            (r'[0-9][0-9_]*(?:\.[0-9][0-9_]*(?:[eE][+-]?[0-9][0-9_]*)?|'
             r'[eE][+-]?[0-9][0-9_]*)' + _float_suffix, Number.Float),
            (r'[0-9][0-9_]*f(?:16|32|64)\b', Number.Float),
            (r'[0-9][0-9_]*' + _int_suffix, Number.Integer),

            # Path separator, operators, and punctuation
            (r'::', Punctuation),
            (
                r'(?:<<=|>>=|\.\.=|\.\.\.|\.\.|->|=>|==|!=|<=|>=|&&|\|\||<<|>>|'
                r'[-+*/%&|^]=|[-+*/%&|^<>!=~@?$])',
                Operator,
            ),
            (r'[{}()\[\],.;:]', Punctuation),

            # Identifiers
            (_ident, Name),
        ],
        'comment': [
            (r'[^*/]+', Comment.Multiline),
            (r'/\*', Comment.Multiline, '#push'),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[*/]', Comment.Multiline),
        ],
        'string': [
            (r'"', String, '#pop'),
            (r'\\(?:["\\nrt0]|u\{[0-9a-fA-F]{1,6}\})', String.Escape),
            (r'[^\\"]+', String),
            (r'\\.', String.Escape),
            (r'\\', String),
        ],
        'attribute': [
            (r'"', String, 'string'),
            (r'\[', Comment.Preproc, '#push'),
            (r'\]', Comment.Preproc, '#pop'),
            (r'[^"\[\]]+', Comment.Preproc),
        ],
        'funcname': [
            (r'\s+', Whitespace),
            (_ident, Name.Function, '#pop'),
            default('#pop'),
        ],
        'typename': [
            (r'\s+', Whitespace),
            (_ident, Name.Class, '#pop'),
            default('#pop'),
        ],
        'modname': [
            (r'\s+', Whitespace),
            (_ident, Name.Namespace, '#pop'),
            default('#pop'),
        ],
    }
