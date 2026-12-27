"""
    Pygments SVG formatter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from io import StringIO

import pytest

from pygments.formatters import SvgFormatter
from pygments.token import Token

INJECTION = '"><g x="'


def _format(**options):
    outfile = StringIO()
    SvgFormatter(**options).format([(Token.Text, 'x\n')], outfile)
    return outfile.getvalue()


@pytest.mark.parametrize('option', ['fontfamily', 'fontsize'])
def test_options_are_escaped_by_default(option):
    svg = _format(**{option: INJECTION})
    assert svg.count('<g ') == 1
    assert '&quot;&gt;&lt;g x=&quot;' in svg


def test_adjacent_tokens_with_the_same_style_are_one_tspan():
    outfile = StringIO()
    SvgFormatter(nowrap=True).format(
        [(Token.Keyword, 'if'), (Token.Keyword.Constant, 'None'),
         (Token.Text, ''), (Token.Keyword, ' or')], outfile)
    assert outfile.getvalue().count('<tspan') == 1
    assert 'ifNone&#160;or</tspan>' in outfile.getvalue()


@pytest.mark.parametrize('option', ['fontfamily', 'fontsize'])
def test_raw_options(option):
    svg = _format(raw_options=True, **{option: INJECTION})
    assert svg.count('<g ') == 2
    assert INJECTION in svg
