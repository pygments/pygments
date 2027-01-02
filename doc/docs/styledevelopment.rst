.. -*- mode: rst -*-

====================
Write your own style
====================

So, how to create a style? All you have to do is to subclass `Style` and
define some styles:

.. sourcecode:: python

    from pygments.style import Style
    from pygments.token import Token, Comment, Keyword, Name, String, \
         Error, Generic, Number, Operator


    class YourStyle(Style):

        styles = {
            Token:                  '',
            Comment:                'italic #888',
            Keyword:                'bold #005',
            Name:                   '#f00',
            Name.Class:             'bold #0f0',
            Name.Function:          '#0f0',
            String:                 'bg:#eee #111'
        }

That's it, save it as ``your.py``. There are just a few rules. When you define a style for `Name`
the style automatically also affects `Name.Function` and so on. If you
defined ``'bold'`` and you don't want boldface for a subtoken use ``'nobold'``.

(Philosophy: the styles aren't written in CSS syntax since this way
they can be used for a variety of formatters.)

``Token`` is the default style inherited by all token types.

To make the style usable for Pygments, you must

* either register it as a plugin (see :doc:`the plugin docs <plugins>`)
* or update the ``pygments.styles`` subpackage directory. For example:

  * add ``your.py`` file
  * regenerate the mappings file using ``tox -e mapfiles``

To try out a style without doing either, give its file to ``pygmentize``::

    $ pygmentize -x -O style=your.py:YourStyle test.py

.. note::

    You should *only* add it to the ``pygments.styles`` subdirectory if you are
    working on a contribution to Pygments. You should not use that
    method to extend an already existing copy of Pygments, use the plugins
    mechanism for that.


Style Rules
===========

Here a small overview of all allowed styles:

``bold``
    render text as bold
``nobold``
    don't render text as bold (to prevent subtokens being highlighted bold)
``italic``
    render text italic
``noitalic``
    don't render text as italic
``underline``
    render text underlined
``nounderline``
    don't render text underlined
``mono``
    use the monospaced font family in LaTeX
``sans``
    use the sans-serif font family in LaTeX
``roman``
    use the roman font family in LaTeX
``bg:``
    transparent background
``bg:#000000``
    background color (black)
``border:``
    no border
``border:#ffffff``
    border color (white)
``#ff0000``
    text color (red)
``noinherit``
    don't inherit styles from supertoken

Note that there may not be a space between ``bg:`` and the color value
since the style definition string is split at whitespace.
Also, using named colors is not allowed since the supported color names
vary for different formatters.

Furthermore, not all lexers might support every style.


Style attributes
================

Besides ``styles``, a style class can set these attributes (colors are
given as ``#rrggbb`` strings); formatters that support them, such as the HTML
formatter, use them for the parts of the output that are not tokens:

``background_color``
    overall background color
``highlight_color``
    background color of highlighted lines (``hl_lines``)
``line_number_color``
    font color of line numbers
``line_number_background_color``
    background color of line numbers
``line_number_special_color``
    font color of the "special" line numbers (see the ``linenospecial``
    option of the HTML formatter)
``line_number_special_background_color``
    background color of the "special" line numbers

For example::

    class YourStyle(Style):
        background_color = '#202020'
        line_number_color = '#aaaaaa'
        line_number_background_color = 'transparent'
        styles = {...}
