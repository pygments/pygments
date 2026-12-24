"""
    Basic style tests
    ~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import dataclasses

import pytest

from pygments.style import Style, hex_color
from pygments.token import Keyword, Name, String, Token


class ColorStyle(Style):
    background_color = 'transparent'
    highlight_color = '#abc'
    line_number_color = 'inherit'
    line_number_background_color = 'ansired'
    styles = {
        Token: 'var(--fg) bg:transparent',
        Keyword: '#f00 bg:ansiblue border:ansigreen',
        Name: 'calc(1) border:#0F0 bold roman',
        String: '#ABCDEF border:transparent',
    }


@pytest.mark.parametrize('color, expected', [
    ('#aabbcc', '#aabbcc'),
    ('#ABCDEF', '#ABCDEF'),
    ('#abc', '#aabbcc'),
    ('aabbcc', '#aabbcc'),
    ('ansired', '#7f0000'),
    ('ansibrightred', '#ff0000'),
    ('#ansired', '#ff0000'),
    ('transparent', None),
    ('inherit', None),
    ('var(--color)', None),
    ('calc(1)', None),
    ('#abcd', None),
    ('#ggg', None),
    ('', None),
    (None, None),
])
def test_hex_color(color, expected):
    assert hex_color(color) == expected


def test_token_style():
    # a color without an RGB value is None
    style = ColorStyle.token_style(Token)
    assert style.color is None
    assert style.bgcolor is None
    assert style.border is None
    assert not style.bold

    style = ColorStyle.token_style(Keyword)
    assert style.color == '#ff0000'
    assert style.bgcolor == '#00007f'
    assert style.border == '#007f00'
    assert style.ansicolor is None
    assert style.bgansicolor == 'ansiblue'

    style = ColorStyle.token_style(Name)
    assert style.color is None
    assert style.border == '#00FF00'
    assert style.bold
    assert style.roman
    assert not style.italic
    assert not style.sans

    assert ColorStyle.token_style(String).border is None


def test_token_style_of_an_undefined_token():
    # the nearest parent that the style defines
    assert Keyword.Custom not in ColorStyle._styles
    assert ColorStyle.token_style(Keyword.Custom) == \
        ColorStyle.token_style(Keyword)
    assert ColorStyle.token_style(Keyword.Custom.Deeper, css_colors=True) == \
        ColorStyle.token_style(Keyword, css_colors=True)
    assert ColorStyle.token_style(Token.Custom) == ColorStyle.token_style(Token)


def test_token_style_is_immutable():
    with pytest.raises(dataclasses.FrozenInstanceError):
        ColorStyle.token_style(Token).color = '#000000'


def test_token_style_css_colors():
    # CSS values stay, and an RGB value is in the shortest form
    style = ColorStyle.token_style(Token, css_colors=True)
    assert style.color == 'var(--fg)'
    assert style.bgcolor == 'transparent'
    assert style.border is None

    style = ColorStyle.token_style(Keyword, css_colors=True)
    assert style.color == '#F00'
    assert style.bgcolor == '#00007F'
    assert style.border == '#007F00'
    assert style.bgansicolor == 'ansiblue'

    assert ColorStyle.token_style(Name, css_colors=True).color == 'calc(1)'
    assert ColorStyle.token_style(Name, css_colors=True).border == '#0F0'
    assert ColorStyle.token_style(String, css_colors=True).color == '#ABCDEF'
    assert ColorStyle.token_style(String, css_colors=True).border == 'transparent'


def test_iter_styles():
    styles = dict(ColorStyle.iter_styles())
    assert styles[Keyword] == ColorStyle.token_style(Keyword)
    assert dict(ColorStyle.iter_styles(css_colors=True))[Token] == \
        ColorStyle.token_style(Token, css_colors=True)


def test_global_colors():
    colors = ColorStyle.global_colors()
    assert colors.background_color is None
    assert colors.highlight_color == '#aabbcc'
    assert colors.line_number_color is None
    assert colors.line_number_background_color == '#7f0000'
    assert colors.line_number_special_color == '#000000'


def test_global_colors_css_colors():
    colors = ColorStyle.global_colors(css_colors=True)
    assert colors.background_color == 'transparent'
    assert colors.highlight_color == '#ABC'
    assert colors.line_number_color == 'inherit'
    assert colors.line_number_background_color == '#7F0000'
    assert colors.line_number_special_color == '#000'


def test_deprecated_style_for_token():
    with pytest.warns(DeprecationWarning, match='token_style'):
        style = ColorStyle.style_for_token(Keyword)
    # RGB colors are without the ``#``
    assert style['color'] == 'ff0000'
    assert style['bgcolor'] == '00007f'
    assert style['bgansicolor'] == 'ansiblue'
    assert style['border'] == 'ansigreen'
    assert style['roman'] is None


def test_deprecated_style_iteration():
    with pytest.warns(DeprecationWarning, match='iter_styles'):
        styles = dict(ColorStyle)
    assert styles[Keyword]['color'] == 'ff0000'
    with pytest.warns(DeprecationWarning, match='iter_styles'):
        assert dict(ColorStyle.list_styles()) == styles
