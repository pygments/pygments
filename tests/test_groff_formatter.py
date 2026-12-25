"""
    Pygments Groff formatter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import io
import re

from pygments import highlight
from pygments.lexer import RegexLexer
from pygments.lexers import PythonLexer
from pygments.style import Style
from pygments.styles import get_all_styles
from pygments.token import Token
from pygments.formatters import GroffFormatter


# FIXME: more thorough tests

def test_basic():
    code = """
for it in that:
    do(it)

import this
"""
    expected = r""".defcolor 000080 rgb #000080
.defcolor 0000FF rgb #0000FF
.defcolor 0044DD rgb #0044DD
.defcolor 008000 rgb #008000
.defcolor 008400 rgb #008400
.defcolor 19177C rgb #19177C
.defcolor 3D7B7B rgb #3D7B7B
.defcolor 666666 rgb #666666
.defcolor 687822 rgb #687822
.defcolor 717171 rgb #717171
.defcolor 767600 rgb #767600
.defcolor 800080 rgb #800080
.defcolor 880000 rgb #880000
.defcolor 9C6500 rgb #9C6500
.defcolor A00000 rgb #A00000
.defcolor A45A77 rgb #A45A77
.defcolor AA22FF rgb #AA22FF
.defcolor AA5D1F rgb #AA5D1F
.defcolor B00040 rgb #B00040
.defcolor BA2121 rgb #BA2121
.defcolor CB3F38 rgb #CB3F38
.defcolor E40000 rgb #E40000
.defcolor bbbbbb rgb #bbbbbb
.nf
\f[CR]
\m[008000]\f[CB]for\f[CR]\m[] it \m[AA22FF]\f[CB]in\f[CR]\m[] that:
    do(it)

\m[008000]\f[CB]import\f[CR]\m[]\m[bbbbbb] \m[]\m[0000FF]\f[CB]this\f[CR]\m[]

.fi"""
    assert highlight(code, PythonLexer(), GroffFormatter()) == expected


class ToyLexer(RegexLexer):
    tokens = {
        "root": [
            ("a", Token.Name),
            ("b", Token.Name.Custom),
        ],
    }

class ToyStyle(Style):
    styles = {
        Token.Name: "bold",
    }


def test_inheritance_custom_tokens():
    expected = r""".nf
\f[CR]
\f[CB]a\f[CR]\f[CB]b\f[CR]

.fi"""
    assert highlight("ab", ToyLexer(), GroffFormatter(style=ToyStyle)) == expected


def test_wrap_does_not_duplicate_characters():
    # A piece longer than ``wrap`` that does not end in a newline must not
    # have a character duplicated when it is soft-wrapped. The tail slice used
    # to reach one character too far to the left when there was no trailing
    # newline, repeating the last character of the preceding full chunk.
    fmt = GroffFormatter(wrap=4)
    assert fmt._wrap_line("abcdefghij") == "abcd\nefgh\nij"

    # A piece that does end in a newline still keeps that trailing newline.
    fmt = GroffFormatter(wrap=4)
    assert fmt._wrap_line("123456\n") == "1234\n56\n"


def test_escape_chars_astral_code_points():
    # groff_char(7): a Unicode code point "can be accessed with four to six
    # hexadecimal digits, with hexadecimal letters accepted in uppercase form
    # only".  Code points above U+FFFF used to be written with eight digits,
    # which groff rejects ("special character 'u0001F600' not defined") and
    # drops the character from the output.
    fmt = GroffFormatter()
    assert fmt._escape_chars('\u00e9') == r'\[u00E9]'
    assert fmt._escape_chars('\u20ac') == r'\[u20AC]'
    assert fmt._escape_chars('\U0001f600') == r'\[u1F600]'
    assert fmt._escape_chars('\U00020b9f') == r'\[u20B9F]'

    for char in '\u00a0\u00e9\u0100\u20ac\U0001f600\U00020b9f\U0010fffd':
        digits = fmt._escape_chars(char)[3:-1]
        assert 4 <= len(digits) <= 6, (char, digits)
        assert digits == digits.upper()
        assert int(digits, 16) == ord(char)


def test_define_background_colors():
    class BgStyle(Style):
        styles = {
            Token.Name: 'bg:#112233',
            Token.Error: '#FF0000 bg:#FAA',
            Token.Comment: 'bg:ansigreen',
            Token.String: '#112233 bg:#112233',
            Token.Keyword: 'bg:transparent',
        }

    out = highlight('a$', ToyLexer(), GroffFormatter(style=BgStyle))
    defcolors = [line for line in out.splitlines() if line.startswith('.defcolor ')]
    assert defcolors == [
        '.defcolor 007f00 rgb #007f00',
        '.defcolor 112233 rgb #112233',
        '.defcolor FF0000 rgb #FF0000',
        '.defcolor FFAAAA rgb #FFAAAA',
    ]
    assert r'\M[112233]a\M[]' in out


def test_all_builtin_styles_define_referenced_colors():
    color_ref_re = re.compile(r'\\[mM]\[([^\]]+)\]')
    for style_name in get_all_styles():
        fmt = GroffFormatter(style=style_name)
        buf = io.StringIO()
        fmt._define_colors(buf)
        defined = {
            line.split()[1]
            for line in buf.getvalue().splitlines()
            if line.startswith('.defcolor ')
        }
        referenced = {
            match.group(1)
            for start, _ in fmt.styles.values()
            for match in color_ref_re.finditer(start)
        }
        assert referenced <= defined, (
            f'Style {style_name!r} references undefined groff colors: '
            f'{sorted(referenced - defined)}'
        )
