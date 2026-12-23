"""
    Pygments IRC formatter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from io import StringIO

from pygments.lexers import PythonLexer
from pygments.formatters import IRCFormatter
from pygments.token import Keyword

tokensource = list(PythonLexer().get_tokens("lambda x: 123"))
newlinetokensource = list(PythonLexer().get_tokens("from \\\n\\\n    os import  path\n"))

def test_correct_output():
    hfmt = IRCFormatter()
    houtfile = StringIO()
    hfmt.format(tokensource, houtfile)

    assert '\x0302lambda\x03 x: \x0302123\x03\n' == houtfile.getvalue()

def test_linecount_output():
    hfmt = IRCFormatter(linenos = True)
    houtfile = StringIO()
    hfmt.format(newlinetokensource, houtfile)

    expected_out = '0001: \x0302from\x03\x0315 \\\x03\n0002: \x0315\\\x03\n0003: \x0315    \x03\x1d\x0310os\x03\x1d\x0315 \x03\x0302import\x03  path\n0004: '
    assert expected_out == houtfile.getvalue()

def test_partial_colorscheme_does_not_hang():
    class GuardedColorscheme(dict):
        def __init__(self, *args, **kwargs):
            super().__init__(*args, **kwargs)
            self.lookups = 0

        def get(self, key, default=None):
            self.lookups += 1
            if self.lookups > 1000:
                raise AssertionError('colorscheme lookup made no progress')
            return super().get(key, default)

    hfmt = IRCFormatter(colorscheme=GuardedColorscheme(
        {Keyword: ('blue', 'brightblue')}))
    houtfile = StringIO()
    hfmt.format(list(PythonLexer().get_tokens("if x:\n    pass\n")), houtfile)
    assert houtfile.getvalue() == '\x0302if\x03 x:\n    \x0302pass\x03\n'

def test_control_chars_escaped():
    hfmt = IRCFormatter()
    houtfile = StringIO()
    hfmt.format(PythonLexer().get_tokens('"\x1b]0;pwned\x07"'), houtfile)

    assert '\x1b' not in houtfile.getvalue()
    assert '^[]0;pwned^G' in houtfile.getvalue()
