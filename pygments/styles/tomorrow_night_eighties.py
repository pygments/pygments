"""
    pygments.styles.tomorrow_night_eighties
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    Tomorrow Night Eighties colour scheme.

    The palette is from the Tomorrow Theme by Chris Kempson
    (https://github.com/chriskempson/tomorrow-theme, MIT license).

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.style import Style
from pygments.token import Comment, Error, Generic, Keyword, Name, Number, \
    Operator, Punctuation, String, Token


__all__ = ['TomorrowNightEightiesStyle']

BACKGROUND = '#2d2d2d'
SELECTION = '#515151'
FOREGROUND = '#cccccc'
COMMENT = '#999999'
RED = '#f2777a'
ORANGE = '#f99157'
YELLOW = '#ffcc66'
GREEN = '#99cc99'
AQUA = '#66cccc'
BLUE = '#6699cc'
PURPLE = '#cc99cc'


class TomorrowNightEightiesStyle(Style):
    """
    The dark "Tomorrow Night Eighties" variant of the Tomorrow Theme.

    .. versionadded:: 2.22
    """
    name = 'tomorrow-night-eighties'

    background_color = BACKGROUND
    highlight_color = SELECTION

    styles = {
        Token:                  FOREGROUND,

        Comment:                COMMENT,

        Error:                  RED,

        Keyword:                PURPLE,
        Keyword.Namespace:      AQUA,
        Keyword.Type:           YELLOW,

        Operator:               AQUA,

        Punctuation:            FOREGROUND,

        Name.Attribute:         BLUE,
        Name.Class:             YELLOW,
        Name.Constant:          RED,
        Name.Decorator:         AQUA,
        Name.Exception:         RED,
        Name.Function:          BLUE,
        Name.Namespace:         YELLOW,
        Name.Other:             BLUE,
        Name.Tag:               AQUA,
        Name.Variable:          RED,

        Number:                 ORANGE,

        String:                 GREEN,
        String.Doc:             COMMENT,
        String.Escape:          ORANGE,
        String.Interpol:        ORANGE,

        Generic.Deleted:        RED,
        Generic.Emph:           'italic',
        Generic.Error:          RED,
        Generic.Heading:        'bold',
        Generic.Inserted:       GREEN,
        Generic.Prompt:         'bold ' + COMMENT,
        Generic.Strong:         'bold',
        Generic.Subheading:     'bold ' + AQUA,
        Generic.Traceback:      RED,
    }
