"""
    Pygments image formatter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from io import BytesIO

import pytest

from pygments.formatters.img import ImageFormatter, pil_available
from pygments.lexers import PythonLexer
from pygments.style import Style
from pygments.token import Token

pytestmark = pytest.mark.skipif(not pil_available,
                                reason='PIL is not available')


class NonHexColorStyle(Style):
    background_color = 'transparent'
    highlight_color = 'var(--highlight)'
    styles = {
        Token: 'transparent bg:transparent',
        Token.Keyword: 'var(--keyword) bg:calc(1)',
        Token.String: '#f00 bg:#0f0',
    }


def test_non_hex_style_colors():
    # Style colors such as 'transparent', 'var(...)' and 'calc(...)' are
    # accepted by Style, but cannot be rendered into an image. The
    # formatter should fall back to its default colors instead of
    # crashing in PIL.
    formatter = ImageFormatter(style=NonHexColorStyle, hl_lines=[1])
    outfile = BytesIO()
    formatter.format(PythonLexer().get_tokens('def f():\n    return "x"\n'),
                     outfile)
    assert outfile.getvalue().startswith(b'\x89PNG')
