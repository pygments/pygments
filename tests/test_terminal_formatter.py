"""
    Pygments terminal formatter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re
from io import StringIO

import pytest

from pygments.lexers.sql import PlPgsqlLexer
from pygments.formatters import TerminalFormatter, Terminal256Formatter, \
    TerminalTrueColorFormatter, HtmlFormatter, LatexFormatter, \
    IRCFormatter, GroffFormatter

from pygments.style import Style
from pygments.token import Token
from pygments.lexers import Python3Lexer
from pygments import highlight

DEMO_TEXT = '''\
-- comment
select
* from bar;
'''
DEMO_LEXER = PlPgsqlLexer
DEMO_TOKENS = list(DEMO_LEXER().get_tokens(DEMO_TEXT))

ANSI_RE = re.compile(r'\x1b[\w\W]*?m')


def strip_ansi(x):
    return ANSI_RE.sub('', x)


def test_reasonable_output():
    out = StringIO()
    TerminalFormatter().format(DEMO_TOKENS, out)
    plain = strip_ansi(out.getvalue())
    assert DEMO_TEXT.count('\n') == plain.count('\n')
    print(repr(plain))

    for a, b in zip(DEMO_TEXT.splitlines(), plain.splitlines()):
        assert a == b


def test_reasonable_output_lineno():
    out = StringIO()
    TerminalFormatter(linenos=True).format(DEMO_TOKENS, out)
    plain = strip_ansi(out.getvalue())
    assert DEMO_TEXT.count('\n') + 1 == plain.count('\n')
    print(repr(plain))

    for a, b in zip(DEMO_TEXT.splitlines(), plain.splitlines()):
        assert a in b


class MyStyle(Style):
    styles = {
        Token.Comment:    'ansibrightblack',
        Token.String:     'ansibrightblue bg:ansired',
        Token.Number:     'ansibrightgreen bg:ansigreen',
        Token.Number.Hex: 'ansigreen bg:ansibrightred',
        Token.Other:      '#3366AA'
    }


CODE = '''
# this should be a comment
print("Hello World")
async def function(a,b,c, *d, **kwarg:Bool)->Bool:
    pass
    return 123, 0xb3e3

'''


def test_style_html():
    style = HtmlFormatter(style=MyStyle).get_style_defs()
    assert '#555' in style, "ansigray for comment not html css style"
    assert '36A' in style, "6-character style was not shortened"


def test_others_work():
    """Check other formatters don't crash."""
    highlight(CODE, Python3Lexer(), LatexFormatter(style=MyStyle))
    highlight(CODE, Python3Lexer(), HtmlFormatter(style=MyStyle))


def test_control_chars_escaped():
    """Control sequences in the input must not reach the terminal."""
    # C0 (ESC, BEL, BS), C1 (8-bit CSI and OSC, ST), and tab and newline,
    # which are kept
    code = '"\x1b]0;pwned\x07\x08\x9b2J\x9d0;x\x9c\ty"\n'
    for fmt in (TerminalFormatter(), Terminal256Formatter()):
        out = strip_ansi(highlight(code, Python3Lexer(), fmt))
        assert out == '"^[]0;pwned^G^HM-^[2JM-^]0;xM-^\\\ty"\n'


def test_256esc_seq():
    """
    Test that a few escape sequences are actually used when using ansi<> color
    codes.
    """
    def termtest(x):
        return highlight(x, Python3Lexer(),
                         Terminal256Formatter(style=MyStyle))

    assert '32;101' in termtest('0x123')
    assert '92;42' in termtest('123')
    assert '90' in termtest('#comment')
    assert '94;41' in termtest('"String"')


@pytest.mark.parametrize('formatter', [Terminal256Formatter,
                                       TerminalTrueColorFormatter])
def test_colors_without_rgb_value_are_ignored(formatter):
    class NonRgbStyle(Style):
        styles = {Token: 'transparent bg:var(--bg)',
                  Token.Keyword: 'calc(1) bg:transparent bold'}

    out = highlight('if x:\n  pass\n', Python3Lexer(),
                    formatter(style=NonRgbStyle))
    # neither a foreground (38;...) nor a background (48;...) color is set
    assert '38;' not in out
    assert '48;' not in out
    assert '\x1b[01m' in out  # the bold of the keywords is kept


@pytest.mark.parametrize('formatter', [TerminalFormatter,
                                       Terminal256Formatter,
                                       IRCFormatter,
                                       GroffFormatter])
def test_lineno_formatter_reuse(formatter):
    """Reusing a formatter must restart line numbers at 1."""
    fmt = formatter(linenos=True)
    code = 'x = 1\ny = 2\n'
    first = highlight(code, Python3Lexer(), fmt)
    second = highlight(code, Python3Lexer(), fmt)
    assert second == first
    assert '0001' in second or '   1' in second
