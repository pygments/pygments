"""
    pygments.styles.igor
    ~~~~~~~~~~~~~~~~~~~~

    Igor Pro default style.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.style import Style
from pygments.token import Keyword, Name, Comment, String, Generic


__all__ = ['IgorStyle']


class IgorStyle(Style):
    """
    Pygments version of the official colors for Igor Pro procedures.
    """

    name = 'igor'

    styles = {
        Comment:                'italic #FF0000',
        Keyword:                '#0000FF',
        Name.Function:          '#C34E00',
        Name.Function.Call:     'noinherit',
        Name.Decorator:         '#CC00A3',
        Name.Class:             '#007575',
        Name.Class.Ref:         'noinherit',
        Generic.Heading:        'bold #C34E00',
        Generic.Subheading:     '#C34E00',
        String:                 '#009C00'
    }
