"""
    pygments.lexers.go
    ~~~~~~~~~~~~~~~~~~

    Lexers for the Google Go language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re

from pygments.lexer import RegexLexer, bygroups, default, include, words
from pygments.token import Text, Comment, Operator, Keyword, Name, String, \
    Number, Punctuation, Whitespace

__all__ = ['GoLexer', 'GoModLexer']


class GoLexer(RegexLexer):
    """
    For Go source.
    """
    name = 'Go'
    url = 'https://go.dev/'
    filenames = ['*.go']
    aliases = ['go', 'golang']
    mimetypes = ['text/x-gosrc']
    version_added = '1.2'

    # A hexadecimal float requires a binary exponent, even with a radix point.
    _hex_digits = r'[0-9a-fA-F](?:_?[0-9a-fA-F])*'
    _digits = r'[0-9](?:_?[0-9])*'
    _hex_float = (rf'0[xX](?:_?{_hex_digits}(?:\.(?:{_hex_digits})?)?|\.{_hex_digits})'
                  rf'[pP][+-]?{_digits}')
    _exponent = rf'[eE][+-]?{_digits}'
    _dec_float = (rf'(?:{_digits}(?:\.(?:{_digits})?(?:{_exponent})?|{_exponent})|'
                  rf'\.{_digits}(?:{_exponent})?)')
    _int_lit = (rf'(?:0[bB]_?[01](?:_?[01])*|0[oO]_?[0-7](?:_?[0-7])*|'
                rf'0[xX]_?{_hex_digits}|{_digits})')

    tokens = {
        'root': [
            (r'\n', Whitespace),
            (r'\s+', Whitespace),
            (r'(\\)(\n)', bygroups(Text, Whitespace)),  # line continuations
            (r'//(.*?)$', Comment.Single),
            (r'/(\\\n)?[*][\s\S]*?(?:[*](\\\n)?/|\Z)', Comment.Multiline),
            (r'(import|package)\b', Keyword.Namespace),
            (r'(var|func|struct|type|interface|const)\b',
             Keyword.Declaration),
            (words((
                'break', 'default', 'select', 'case', 'defer', 'go',
                'else', 'goto', 'switch', 'fallthrough', 'if', 'range',
                'continue', 'for', 'return'), suffix=r'\b'),
             Keyword),
            (r'(true|false|iota|nil)\b', Keyword.Constant),
            (words((
                'print', 'println', 'panic', 'recover', 'close', 'complex',
                'real', 'imag', 'len', 'cap', 'append', 'copy', 'delete',
                'new', 'make', 'min', 'max', 'clear'), suffix=r'\b(\()'),
             bygroups(Name.Builtin, Punctuation)),
            (words((
                'uint', 'uint8', 'uint16', 'uint32', 'uint64',
                'int', 'int8', 'int16', 'int32', 'int64',
                'float32', 'float64', 'map', 'chan',
                'complex64', 'complex128', 'byte', 'rune',
                'string', 'bool', 'error', 'uintptr', 'any', 'comparable'), suffix=r'\b'),
             Keyword.Type),
            # https://go.dev/ref/spec
            # imaginary_lit
            (rf'(?:{_hex_float}|{_dec_float}|{_int_lit})i', Number),
            # float_lit
            (_hex_float, Number.Float),
            (_dec_float, Number.Float),
            # int_lit
            # -- binary_lit
            (r'0[bB](_?[01])+', Number.Bin),
            # -- octal_lit
            (r'0[oO]?(_?[0-7])+', Number.Oct),
            # -- hex_lit
            (r'0[xX](_?[0-9a-fA-F])+', Number.Hex),
            # -- decimal_lit
            (r'0|[1-9](_?[0-9])*', Number.Integer),
            # rune_lit
            (r"(')(\\(?:[0-7]{3}|x[0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|U[0-9a-fA-F]{8}"
             r"|['\\abfnrtv]))(')",
             bygroups(String.Char, String.Escape, String.Char)),
            (r"'[^'\\\n]'", String.Char),
            # string_lit
            # -- raw_string_lit
            (r'`[^`]*`', String.Backtick),
            # -- interpreted_string_lit
            (r'"[^"\\\n]*"', String), # single token in simple cases
            (r'"', String, 'string'),
            # operators
            (r'(<<=|>>=|<<|>>|<=|>=|&\^=|&\^|\+=|-=|\*=|/=|%=|&=|\|=|\^=|&&|\|\|'
             r'|<-|\+\+|--|==|!=|:=|[+\-*/%&!=<>|^])', Operator),
            # punctuation
            (r'\.\.\.|[()\[\]{}.,;:~]', Punctuation),
            # identifier
            (r'[^\W\d]\w*', Name.Other),
        ],
        'string': [
            (r'\\([0-7]{3}|x[0-9a-fA-F]{2}|u[0-9a-fA-F]{4}|U[0-9a-fA-F]{8}|["\\abfnrtv])', String.Escape),
            (r'[^"\\\n]*"', String, '#pop'),
            (r'[^"\\\n]+', String)
        ]
    }


class GoModLexer(RegexLexer):
    """For Go module (``go.mod``) files."""

    name = 'Go Module'
    url = 'https://go.dev/ref/mod#go-mod-file'
    aliases = ['gomod', 'go-mod']
    filenames = ['go.mod']
    version_added = '2.22'

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            (r'//[^\n]*', Comment.Single),
            (words(('module', 'go', 'toolchain', 'require', 'exclude',
                    'replace', 'retract', 'godebug', 'tool', 'ignore'),
                   suffix=r'(?=[\s(]|$)'), Keyword, 'directive'),
            default('directive'),
        ],
        'directive': [
            (r'\n', Whitespace, '#pop'),
            (r'\(', Punctuation, 'block'),
            include('common'),
        ],
        'block': [
            (r'\)', Punctuation, '#pop'),
            (r'\n', Whitespace),
            include('common'),
        ],
        'common': [
            (r'[ \t\r]+', Whitespace),
            (r'//[^\n]*', Comment.Single),
            (r'=>', Operator),
            (r'[()\[\],]', Punctuation),
            (r'"', String.Double, 'string'),
            (r'v?\d+(?:\.\d+)+(?:[-+][\w.+-]+)?(?=[\s,)\]]|$)', Number),
            (r'[^\s()\[\],"]+', Name),
        ],
        'string': [
            (r'\\.', String.Escape),
            (r'"', String.Double, '#pop'),
            (r'[^"\\]+', String.Double),
        ],
    }

    def analyse_text(text):
        if re.search(r'^[ \t]*module[ \t]+\S+', text, re.MULTILINE):
            if re.search(r'^[ \t]*go[ \t]+\d+\.\d+', text, re.MULTILINE):
                return 0.8
            return 0.2
