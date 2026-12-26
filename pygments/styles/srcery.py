"""
    pygments.styles.srcery
    ~~~~~~~~~~~~~~~~~~~~~~

    Pygments version of the "srcery" vim theme.
    https://github.com/srcery-colors/srcery-vim

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.style import Style
from pygments.token import Token, Keyword, Name, Comment, String, Error, \
     Number, Operator, Generic, Punctuation


__all__ = ['SrceryStyle']


class SrceryStyle(Style):
    """
    Pygments version of the "srcery" vim theme.

    .. versionadded:: 2.22
    """

    name = 'srcery'

    background_color = '#121110'  # black
    highlight_color = '#262522'   # gray2 (ColorColumn)

    styles = {
        Token:              '#FCE8C3',  # bright_white (Normal)

        Comment:            'italic #917E6B',  # bright_black
        Comment.Preproc:    '#0AAEB3',         # cyan (PreProc)
        Comment.Special:    'italic #2BE4D0',  # bright_cyan (SpecialComment)

        Keyword:            '#EF2F27',         # red (Keyword / Statement)
        Keyword.Namespace:  '#F75341',         # bright_red (Include)
        Keyword.Type:       'italic #68A8E4',  # bright_blue (Type)

        Operator:           '#C5B088',         # white (Operator)
        Operator.Word:      '#C5B088',         # white (@keyword.operator)
        Punctuation:        '#917E6B',         # bright_black (Delimiter)

        String:             '#98BC37',         # bright_green (String)
        String.Char:        '#519F50',         # green (Character)
        String.Escape:      '#FBB829',         # yellow (SpecialChar)

        Number:             '#FF5C8F',         # bright_magenta (Number / Float)

        Name.Builtin:       '#FBB829',         # yellow (@function.builtin)
        Name.Variable:      '#FCE8C3',         # bright_white (Variable)
        Name.Constant:      '#FF5C8F',         # bright_magenta (Constant)
        Name.Class:         'italic #68A8E4',  # bright_blue (Type)
        Name.Class.Ref:     'noinherit #FCE8C3',
        Name.Function:      '#FBB829',         # yellow (Function)
        Name.Function.Call: 'noinherit #FCE8C3',
        Name.Namespace:     '#0AAEB3',         # cyan (Structure)
        Name.Namespace.Ref: 'noinherit #FCE8C3',
        Name.Exception:     '#EF2F27',         # red (Exception)
        Name.Tag:           '#68A8E4',         # bright_blue
        Name.Attribute:     '#FBB829',         # yellow (htmlArg / @tag.attribute)
        Name.Decorator:     '#FF8700',         # bright_orange (Decorator)

        Generic.Heading:    'bold #68A8E4',         # bright_blue (SrceryH1)
        Generic.Subheading: 'bold #FBB829',         # yellow (SrceryH2)
        Generic.Deleted:    'bg:#4F2321 #FCE8C3',   # dark_red (DiffDelete)
        Generic.Inserted:   'bg:#294229 #FCE8C3',   # dark_green (DiffAdd)
        Generic.Error:      '#F75341',              # bright_red (SrceryDiagError)
        Generic.Emph:       'italic',
        Generic.Strong:     'bold',
        Generic.EmphStrong: 'bold italic',
        Generic.Prompt:     '#917E6B',              # bright_black
        Generic.Output:     '#C5B088',              # white
        Generic.Traceback:  '#EF2F27',              # red

        Error:              'bold bg:#EF2F27 #121110',  # red bg, black fg
    }
