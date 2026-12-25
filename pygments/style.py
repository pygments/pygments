"""
    pygments.style
    ~~~~~~~~~~~~~~

    Basic style object.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import warnings
from dataclasses import dataclass
from typing import Optional

from pygments.token import Token, STANDARD_TYPES

# Default mapping of ansixxx to RGB colors.
_ansimap = {
    # dark
    'ansiblack': '000000',
    'ansired': '7f0000',
    'ansigreen': '007f00',
    'ansiyellow': '7f7f00',
    'ansiblue': '00007f',
    'ansimagenta': '7f007f',
    'ansicyan': '007f7f',
    'ansigray': 'e5e5e5',
    # normal
    'ansibrightblack': '555555',
    'ansibrightred': 'ff0000',
    'ansibrightgreen': '00ff00',
    'ansibrightyellow': 'ffff00',
    'ansibrightblue': '0000ff',
    'ansibrightmagenta': 'ff00ff',
    'ansibrightcyan': '00ffff',
    'ansiwhite': 'ffffff',
}
# mapping of deprecated #ansixxx colors to new color names
_deprecated_ansicolors = {
    # dark
    '#ansiblack': 'ansiblack',
    '#ansidarkred': 'ansired',
    '#ansidarkgreen': 'ansigreen',
    '#ansibrown': 'ansiyellow',
    '#ansidarkblue': 'ansiblue',
    '#ansipurple': 'ansimagenta',
    '#ansiteal': 'ansicyan',
    '#ansilightgray': 'ansigray',
    # normal
    '#ansidarkgray': 'ansibrightblack',
    '#ansired': 'ansibrightred',
    '#ansigreen': 'ansibrightgreen',
    '#ansiyellow': 'ansibrightyellow',
    '#ansiblue': 'ansibrightblue',
    '#ansifuchsia': 'ansibrightmagenta',
    '#ansiturquoise': 'ansibrightcyan',
    '#ansiwhite': 'ansiwhite',
}
ansicolors = set(_ansimap)

_HEX_DIGITS = frozenset('0123456789abcdefABCDEF')


def hex_color(color):
    """
    Return the RGB value of a style color as ``#rrggbb``, or ``None`` if the
    color has no RGB value.

    Style colors can also be ``transparent``, ``inherit`` and the CSS
    functions ``var()`` and ``calc()``; ``None`` is returned for these.  An
    ``ansi*`` color name is mapped to its default RGB value.
    """
    if not color:
        return None
    color = _deprecated_ansicolors.get(color, color)
    if color in _ansimap:
        return '#' + _ansimap[color]
    color = color.removeprefix('#')
    if len(color) == 3:
        color = color[0] * 2 + color[1] * 2 + color[2] * 2
    if len(color) == 6 and _HEX_DIGITS.issuperset(color):
        return '#' + color
    return None


def _style_color(color, css_colors):
    rgb = hex_color(color)
    if not css_colors:
        return rgb
    if rgb is None:
        return color or None
    # the shortest form of the RGB value
    rgb = rgb[1:].upper()
    if rgb[0] == rgb[1] and rgb[2] == rgb[3] and rgb[4] == rgb[5]:
        rgb = rgb[0] + rgb[2] + rgb[4]
    return '#' + rgb


@dataclass(frozen=True)
class TokenStyle:
    """
    The style of a token type, see :meth:`Style.token_style`.

    A color is ``#rrggbb``, or ``None`` if the style does not set it or it has
    no RGB value; with ``css_colors`` it can also be a CSS value such as
    ``transparent`` or ``var(...)``.  If the style gives ``color`` or
    ``bgcolor`` as an ``ansi*`` name, that name is in ``ansicolor`` or
    ``bgansicolor``, and the color is its RGB value.
    """
    color: Optional[str]
    bold: bool
    italic: bool
    underline: bool
    bgcolor: Optional[str]
    border: Optional[str]
    roman: bool
    sans: bool
    mono: bool
    ansicolor: Optional[str]
    bgansicolor: Optional[str]


@dataclass(frozen=True)
class GlobalColors:
    """
    The colors that apply to a style as a whole, see
    :meth:`Style.global_colors`; they are the attributes of the same name of
    the style.  A color is as in :class:`TokenStyle`; with ``css_colors``,
    ``inherit`` is also possible.
    """
    background_color: Optional[str]
    highlight_color: Optional[str]
    line_number_color: Optional[str]
    line_number_background_color: Optional[str]
    line_number_special_color: Optional[str]
    line_number_special_background_color: Optional[str]


class StyleMeta(type):

    def __new__(mcs, name, bases, dct):
        obj = type.__new__(mcs, name, bases, dct)
        for token in STANDARD_TYPES:
            if token not in obj.styles:
                obj.styles[token] = ''

        def colorformat(text):
            if text in ansicolors:
                return text
            if text[0:1] == '#':
                col = text[1:]
                if len(col) == 6:
                    return col
                elif len(col) == 3:
                    return col[0] * 2 + col[1] * 2 + col[2] * 2
            elif text == '':
                return ''
            elif text == 'transparent':
                return text
            elif text.startswith('var') or text.startswith('calc'):
                return text
            assert False, f"wrong color format {text!r}"

        _styles = obj._styles = {}

        for ttype in obj.styles:
            for token in ttype.split():
                if token in _styles:
                    continue
                ndef = _styles.get(token.parent, None)
                styledefs = obj.styles.get(token, '').split()
                if not ndef or token is None:
                    ndef = ['', 0, 0, 0, '', '', 0, 0, 0]
                elif 'noinherit' in styledefs and token is not Token:
                    ndef = _styles[Token][:]
                else:
                    ndef = ndef[:]
                _styles[token] = ndef
                for styledef in obj.styles.get(token, '').split():
                    if styledef == 'noinherit':
                        pass
                    elif styledef == 'bold':
                        ndef[1] = 1
                    elif styledef == 'nobold':
                        ndef[1] = 0
                    elif styledef == 'italic':
                        ndef[2] = 1
                    elif styledef == 'noitalic':
                        ndef[2] = 0
                    elif styledef == 'underline':
                        ndef[3] = 1
                    elif styledef == 'nounderline':
                        ndef[3] = 0
                    elif styledef[:3] == 'bg:':
                        ndef[4] = colorformat(styledef[3:])
                    elif styledef[:7] == 'border:':
                        ndef[5] = colorformat(styledef[7:])
                    elif styledef == 'roman':
                        ndef[6] = 1
                    elif styledef == 'sans':
                        ndef[7] = 1
                    elif styledef == 'mono':
                        ndef[8] = 1
                    else:
                        ndef[0] = colorformat(styledef)

        return obj

    def token_style(cls, token, css_colors=False):
        """
        Return the style of *token* as a :class:`TokenStyle`.

        A color is an RGB value as ``#rrggbb``, or ``None`` if it has no RGB
        value.  With *css_colors*, a color can also be a CSS value such as
        ``transparent`` or ``var(...)``, and an RGB value is in the shortest
        form, as ``#F00``; use this in a formatter for a format that knows
        CSS colors.

        If the style does not define *token*, the style of the nearest parent
        token type that it defines is returned.
        """
        while token not in cls._styles:
            token = token.parent
        t = cls._styles[token]
        color = _deprecated_ansicolors.get(t[0], t[0])
        bgcolor = _deprecated_ansicolors.get(t[4], t[4])
        return TokenStyle(
            color=_style_color(color, css_colors),
            bold=bool(t[1]),
            italic=bool(t[2]),
            underline=bool(t[3]),
            bgcolor=_style_color(bgcolor, css_colors),
            border=_style_color(t[5], css_colors),
            roman=bool(t[6]),
            sans=bool(t[7]),
            mono=bool(t[8]),
            ansicolor=color if color in ansicolors else None,
            bgansicolor=bgcolor if bgcolor in ansicolors else None,
        )

    def iter_styles(cls, css_colors=False):
        """
        Yield ``(token, style)`` for every token the style defines; *style* is
        what :meth:`token_style` returns, see there for *css_colors*.
        """
        for token in cls._styles:
            yield token, cls.token_style(token, css_colors)

    def _legacy_style(cls, token):
        t = cls._styles[token]
        ansicolor = bgansicolor = None
        color = t[0]
        if color in _deprecated_ansicolors:
            color = _deprecated_ansicolors[color]
        if color in ansicolors:
            ansicolor = color
            color = _ansimap[color]
        bgcolor = t[4]
        if bgcolor in _deprecated_ansicolors:
            bgcolor = _deprecated_ansicolors[bgcolor]
        if bgcolor in ansicolors:
            bgansicolor = bgcolor
            bgcolor = _ansimap[bgcolor]

        return {
            'color':        color or None,
            'bold':         bool(t[1]),
            'italic':       bool(t[2]),
            'underline':    bool(t[3]),
            'bgcolor':      bgcolor or None,
            'border':       t[5] or None,
            'roman':        bool(t[6]) or None,
            'sans':         bool(t[7]) or None,
            'mono':         bool(t[8]) or None,
            'ansicolor':    ansicolor,
            'bgansicolor':  bgansicolor,
        }

    def style_for_token(cls, token):
        """
        Return the style of *token* as a dictionary, with RGB colors as
        ``rrggbb``.

        .. deprecated:: 2.22
           Use :meth:`token_style`.
        """
        warnings.warn('style_for_token() is deprecated, use token_style()',
                      DeprecationWarning, stacklevel=2)
        return cls._legacy_style(token)

    def global_colors(cls, css_colors=False):
        """
        Return the colors that apply to the style as a whole as a
        :class:`GlobalColors`; *css_colors* works as for :meth:`token_style`.
        """
        return GlobalColors(
            background_color=_style_color(cls.background_color, css_colors),
            highlight_color=_style_color(cls.highlight_color, css_colors),
            line_number_color=_style_color(cls.line_number_color, css_colors),
            line_number_background_color=_style_color(
                cls.line_number_background_color, css_colors),
            line_number_special_color=_style_color(
                cls.line_number_special_color, css_colors),
            line_number_special_background_color=_style_color(
                cls.line_number_special_background_color, css_colors),
        )

    def list_styles(cls):
        """
        .. deprecated:: 2.22
           Use :meth:`iter_styles`.
        """
        warnings.warn('list_styles() is deprecated, use iter_styles()',
                      DeprecationWarning, stacklevel=2)
        return [(token, cls._legacy_style(token)) for token in cls._styles]

    def styles_token(cls, ttype):
        return ttype in cls._styles

    def __iter__(cls):
        warnings.warn('iterating over a style is deprecated, '
                      'use its iter_styles() method', DeprecationWarning,
                      stacklevel=2)
        return ((token, cls._legacy_style(token)) for token in cls._styles)

    def __len__(cls):
        return len(cls._styles)


class Style(metaclass=StyleMeta):

    #: overall background color (``None`` means transparent)
    background_color = '#ffffff'

    #: highlight background color
    highlight_color = '#ffffcc'

    #: line number font color
    line_number_color = 'inherit'

    #: line number background color
    line_number_background_color = 'transparent'

    #: special line number font color
    line_number_special_color = '#000000'

    #: special line number background color
    line_number_special_background_color = '#ffffc0'

    #: Style definitions for individual token types.
    styles = {}

    #: user-friendly style name (used when selecting the style, so this
    # should be all-lowercase, no spaces, hyphens)
    name = 'unnamed'

    aliases = []

    # Attribute for lexers defined within Pygments. If set
    # to True, the style is not shown in the style gallery
    # on the website. This is intended for language-specific
    # styles.
    web_style_gallery_exclude = False
