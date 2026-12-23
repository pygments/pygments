"""
    pygments.lexers.c3
    ~~~~~~~~~~~~~~~~~

    Lexer for the C3 programming language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, include, words
from pygments.token import Comment, Keyword, Name, Number, Operator, Punctuation, \
    String, Whitespace

__all__ = ['C3Lexer']


class C3Lexer(RegexLexer):
    """Lexer for the C3 programming language."""

    name = 'C3'
    url = 'https://c3-lang.org/'
    aliases = ['c3']
    filenames = ['*.c3', '*.c3i']
    version_added = '2.22'

    _identifier = r'[a-zA-Z_][a-zA-Z_0-9]*'
    _decimal = r'[0-9](?:_?[0-9])*'
    _hexadecimal = r'[0-9a-fA-F](?:_?[0-9a-fA-F])*'
    _int_suffix = r'[uU]?[lL]{0,2}'
    _dec_exponent = r'[eE][+-]?[0-9]+'
    _hex_exponent = r'[pP][+-]?[0-9]+'

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            (r'\A#![^\n]*', Comment.Hashbang),
            (r'//[^\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment'),
            (r'<\*', Comment.Special, 'doc'),
            (r'''(?:b64|x)(?:"[^"]*"|'[^']*'|`[^`]*`)''', String.Other),
            (r'"', String.Double, 'string'),
            (r"'", String.Char, 'char'),
            (r'`', String.Backtick, 'raw-string'),
            include('numbers'),
            (words(('module', 'import'), suffix=r'\b'), Keyword.Namespace),
            (words((
                'alias', 'attrmacro', 'bitstruct', 'const', 'distinct', 'enum',
                'excuse', 'extern', 'fn', 'inline', 'interface', 'macro',
                'static', 'struct', 'tlocal', 'typedef', 'union', 'var',
            ), suffix=r'\b'), Keyword.Declaration),
            (words((
                'asm', 'assert', 'break', 'case', 'catch', 'continue', 'default',
                'defer', 'do', 'else', 'for', 'foreach', 'foreach_r', 'if',
                'lengthof', 'nextcase', 'return', 'switch', 'try', 'while',
            ), suffix=r'\b'), Keyword),
            (words((
                'any', 'bool', 'char', 'double', 'float', 'ichar', 'int',
                'int128', 'iptr', 'long', 'short', 'sz', 'typeid', 'uint',
                'uint128', 'ulong', 'uptr', 'ushort', 'usz', 'void',
            ), suffix=r'\b'), Keyword.Type),
            (words(('false', 'null', 'true'), suffix=r'\b'), Keyword.Constant),
            (words((
                '$assert', '$case', '$default', '$echo', '$else', '$endfor',
                '$endforeach', '$endif', '$endswitch', '$exec', '$for',
                '$foreach', '$if', '$include', '$switch',
            ), suffix=r'\b'), Comment.Preproc),
            (words((
                '$alignof', '$defined', '$eval', '$evaltype', '$extnameof',
                '$nameof', '$offsetof', '$qnameof', '$sizeof', '$stringify',
                '$typefrom', '$typeof',
            ), suffix=r'\b'), Name.Builtin),
            (r'\$\$' + _identifier, Name.Builtin),
            (r'[$#]' + _identifier, Name.Variable),
            (r'@' + _identifier, Name.Decorator),
            (r'_*[A-Z][A-Z_0-9]*[a-z][a-zA-Z_0-9]*\b', Name.Class),
            (r'_*[A-Z][A-Z_0-9]*\b', Name.Constant),
            (_identifier + r'(?=[ \t]*::)', Name.Namespace),
            (_identifier + r'(?=[ \t]*\()', Name.Function),
            (_identifier, Name),
            (r'::|\.\.\.?|[+\-*/%=<>!&|^~?]', Operator),
            (r'[()\[\]{},.:;]', Punctuation),
        ],
        'numbers': [
            # A decimal point cannot consume the first dot of a range.
            (rf'0[xX]{_hexadecimal}(?:\.(?!\.)(?:{_hexadecimal})?'
             rf'(?:{_hex_exponent})?|{_hex_exponent})[fFdD]?', Number.Float),
            (rf'{_decimal}(?:\.(?!\.)(?:{_decimal})?(?:{_dec_exponent})?'
             rf'|{_dec_exponent})[fFdD]?|{_decimal}[fFdD]', Number.Float),
            (rf'0[xX]{_hexadecimal}{_int_suffix}', Number.Hex),
            (rf'0[bB][01](?:_?[01])*{_int_suffix}', Number.Bin),
            (rf'0[oO][0-7](?:_?[0-7])*{_int_suffix}', Number.Oct),
            (rf'{_decimal}{_int_suffix}', Number.Integer),
        ],
        'comment': [
            (r'/\*', Comment.Multiline, '#push'),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[^*/]+|[*/]', Comment.Multiline),
        ],
        'doc': [
            (r'\*>', Comment.Special, '#pop'),
            (r'[^*]+|\*', Comment.Special),
        ],
        'escapes': [
            (r'\\(?:x[0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|U[0-9a-fA-F]{8}|[^\n])',
             String.Escape),
        ],
        'string': [
            (r'"', String.Double, '#pop'),
            include('escapes'),
            (r'[^"\\\n]+', String.Double),
        ],
        'char': [
            (r"'", String.Char, '#pop'),
            include('escapes'),
            (r"[^'\\\n]+", String.Char),
        ],
        'raw-string': [
            (r'``', String.Escape),
            (r'`', String.Backtick, '#pop'),
            (r'[^`]+', String.Backtick),
        ],
    }
