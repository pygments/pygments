"""
    Pygments LaTeX formatter tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import os
import tempfile
from os import path
from io import StringIO
from textwrap import dedent

import pytest

from pygments.formatters import LatexFormatter
from pygments.formatters.latex import LatexEmbeddedLexer
from pygments.lexers import PythonLexer, PythonConsoleLexer
from pygments.token import Token

TESTDIR = path.dirname(path.abspath(__file__))
TESTFILE = path.join(TESTDIR, 'test_latex_formatter.py')


def test_correct_output():
    with open(TESTFILE, encoding='utf-8') as fp:
        tokensource = list(PythonLexer().get_tokens(fp.read()))
    hfmt = LatexFormatter(nowrap=True)
    houtfile = StringIO()
    hfmt.format(tokensource, houtfile)

    assert r'\begin{Verbatim}' not in houtfile.getvalue()
    assert r'\end{Verbatim}' not in houtfile.getvalue()


def test_valid_output():
    with open(TESTFILE, encoding='utf-8') as fp:
        tokensource = list(PythonLexer().get_tokens(fp.read()))
    fmt = LatexFormatter(full=True, encoding='latin1')

    handle, pathname = tempfile.mkstemp('.tex')
    # place all output files in /tmp too
    old_wd = os.getcwd()
    os.chdir(os.path.dirname(pathname))
    tfile = os.fdopen(handle, 'wb')
    fmt.format(tokensource, tfile)
    tfile.close()
    try:
        import subprocess
        po = subprocess.Popen(['latex', '-interaction=nonstopmode',
                               pathname], stdout=subprocess.PIPE)
        ret = po.wait()
        output = po.stdout.read()
        po.stdout.close()
    except OSError as e:
        # latex not available
        pytest.skip(str(e))
    else:
        if ret:
            print(output)
        assert not ret, 'latex run reported errors'

    os.unlink(pathname)
    os.chdir(old_wd)


def test_embedded_lexer():
    # Latex surrounded by '|' should be Escaped
    lexer = LatexEmbeddedLexer('|', '|', PythonConsoleLexer())

    # similar to gh-1516
    src = dedent("""\
    >>> x = 1
    >>> y = mul(x, |$z^2$|)  # these |pipes| are untouched
    >>> y
    |$1 + z^2$|""")

    assert list(lexer.get_tokens(src)) == [
        (Token.Generic.Prompt, '>>> '),
        (Token.Name, 'x'),
        (Token.Text, ' '),
        (Token.Operator, '='),
        (Token.Text, ' '),
        (Token.Literal.Number.Integer, '1'),
        (Token.Text.Whitespace, '\n'),
        (Token.Generic.Prompt, '>>> '),
        (Token.Name, 'y'),
        (Token.Text, ' '),
        (Token.Operator, '='),
        (Token.Text, ' '),
        (Token.Name, 'mul'),
        (Token.Punctuation, '('),
        (Token.Name, 'x'),
        (Token.Punctuation, ','),
        (Token.Text, ' '),
        (Token.Escape, '$z^2$'),
        (Token.Punctuation, ')'),
        (Token.Text, '  '),
        (Token.Comment.Single, '# these |pipes| are untouched'),  # note: not Token.Escape
        (Token.Text.Whitespace, '\n'),
        (Token.Generic.Prompt, '>>> '),
        (Token.Name, 'y'),
        (Token.Text.Whitespace, '\n'),
        (Token.Escape, '$1 + z^2$'),
        (Token.Generic.Output, '\n'),
    ]


def test_embedded_lexer_inherits_options():
    # gh-2975: wrapping a lexer in LatexEmbeddedLexer (as the command line
    # does when `escapeinside` is set) must not override the wrapped lexer's
    # input-preprocessing options such as `stripnl`. Previously the wrapper
    # was built with default options, so `stripnl=False` was ignored and
    # leading/trailing blank lines were stripped anyway.
    from pygments.lexers.special import TextLexer

    inner = TextLexer(stripnl=False)
    wrapped = LatexEmbeddedLexer('|', '|', inner)
    assert wrapped.stripnl is False

    src = '\nLINE\n'
    # The blank leading line survives, exactly as with the unwrapped lexer.
    assert list(wrapped.get_tokens(src)) == list(inner.get_tokens(src))
    assert list(wrapped.get_tokens(src))[0][1].startswith('\n')

    # An option passed explicitly to the wrapper still takes precedence.
    assert LatexEmbeddedLexer('|', '|', inner, stripnl=True).stripnl is True


@pytest.mark.parametrize('token, expected', [
    (Token, r'\PY{tok}{sample}'),
    (Token.Text, r'\PY{txt}{sample}'),
    (Token.Text.Whitespace, r'\PY{+w}{sample}'),
    (Token.Text.Custom, r'\PY{+Custom}{sample}'),
])
def test_root_and_text_tokens_are_styled(token, expected):
    from pygments import format
    from pygments.style import Style

    class RootTextStyle(Style):
        styles = {Token: '#112233', Token.Text: '#445566'}

    formatter = LatexFormatter(style=RootTextStyle, nowrap=True)
    assert format([(token, 'sample')], formatter) == expected
    assert r'\textcolor[rgb]{0.07,0.13,0.20}' in formatter.cmd2def['tok']
    assert r'\textcolor[rgb]{0.27,0.33,0.40}' in formatter.cmd2def['txt']


def test_plain_token_markup_does_not_depend_on_style():
    from pygments import format

    tokens = [(Token, 'root'), (Token.Text, 'plain'),
              (Token.Text.Whitespace, ' '), (Token.Name, 'name')]
    outputs = [format(tokens, LatexFormatter(style=style, nowrap=True))
               for style in ('default', 'monokai', 'vim')]
    assert outputs[0] == outputs[1] == outputs[2]
    assert outputs[0] == (r'\PY{tok}{root}\PY{txt}{plain}'
                          r'\PY{+w}{ }\PY{n}{name}')


def test_text_descendant_does_not_gain_parent_font_styles():
    from pygments import format
    from pygments.style import Style

    class TextStyle(Style):
        styles = {Token.Text: 'bold #0000ff',
                  Token.Text.Whitespace: 'noinherit #ff0000'}

    formatter = LatexFormatter(style=TextStyle, nowrap=True)
    assert format([(Token.Text.Whitespace, 'sample')], formatter) == r'\PY{+w}{sample}'
    assert r'\textbf' not in formatter.cmd2def['w']


@pytest.mark.parametrize('prefix', ['PY', 'Highlight'])
@pytest.mark.parametrize('style', ['default', 'monokai', 'vim'])
def test_traceback_plain_text_uses_style(style, prefix):
    from pygments import highlight
    from pygments.lexers import PythonTracebackLexer

    formatter = LatexFormatter(style=style, commandprefix=prefix, nowrap=True)
    source = '  File "<stdin>", line 1\n    1+\nSyntaxError: invalid syntax\n'
    result = highlight(source, PythonTracebackLexer(), formatter)
    assert rf'\{prefix}{{txt}}{{  File }}' in result
    assert rf'\{prefix}{{txt}}{{, line }}' in result
    assert rf'\{prefix}{{txt}}{{: }}' in result
    if style != 'default':
        assert rf'\{prefix}@tc' in formatter.cmd2def['txt']
    else:
        assert 'txt' not in formatter.cmd2def


@pytest.mark.parametrize('token, name', [(Token, 'tok'), (Token.Text, 'txt')])
def test_plain_tokens_escape_and_preserve_blank_lines(token, name):
    from pygments import format

    formatter = LatexFormatter(nowrap=True, commandprefix='HL')
    result = format([(token, 'a{b}\n\nlast\n')], formatter)
    assert result == (rf'\HL{{{name}}}{{a\HLZob{{}}b\HLZcb{{}}}}' + '\n\n' +
                      rf'\HL{{{name}}}{{last}}' + '\n')
