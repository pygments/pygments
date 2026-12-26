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

from pygments import highlight
from pygments.cmdline import main
from pygments.formatters import LatexFormatter
from pygments.formatters.latex import LatexEmbeddedLexer
from pygments.lexers import CppLexer, JavaLexer, PythonLexer, PythonConsoleLexer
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


@pytest.mark.parametrize('options,comment', [
    ({'mathescape': True}, r'# $\begin{pmatrix}a & b \\ c & d\end{pmatrix}$'),
    ({'texcomments': True}, r'# $\begin{pmatrix}a & b \\ c & d\end{pmatrix}$'),
    ({'escapeinside': '||'}, r'# |$\begin{pmatrix}a & b \\ c & d\end{pmatrix}$|'),
])
def test_escaped_math_alignment(options, comment):
    output = StringIO()
    LatexFormatter(**options).format(PythonLexer().get_tokens(comment), output)
    result = output.getvalue()
    assert r'\catcode`\&=4' in result
    assert r'\begin{pmatrix}a & b \\ c & d\end{pmatrix}' in result


def test_ampersand_without_tex_escaping():
    output = StringIO()
    LatexFormatter().format(PythonLexer().get_tokens('x = a & b'), output)
    result = output.getvalue()
    assert r'\PYZam{}' in result
    assert 'codes=' not in result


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


def test_embedded_lexer_escapeinstr():
    # The Java lexer splits this string into several tokens, so the escape
    # has to be found in the text and not per token.
    src = r'x = "abc.|{\color{cyan}{cyan}}|.xyz";'

    def escapes(**options):
        lexer = LatexEmbeddedLexer('|', '|', JavaLexer(), **options)
        tokens = list(lexer.get_tokens(src))
        assert ''.join(v for _, v in tokens).replace('|', '') == src.replace('|', '') + '\n'
        return [v for t, v in tokens if t is Token.Escape]

    assert escapes() == []
    assert escapes(escapeinstr=True) == [r'{\color{cyan}{cyan}}']


@pytest.mark.parametrize('src, left, right, escapes, errors', [
    # unmatched delimiters are kept, as errors
    ('x = "a|b";', '|', '|', [], ['|']),
    ('x = "a<b";', '<', '>', [], ['<']),
    ('x = "a|b|c|d";', '|', '|', ['b'], ['|']),
    # a closing delimiter alone is plain text, and a second opening one is
    # part of the escape
    ('x = "a>b";', '<', '>', [], []),
    ('x = "a<b<c>d";', '<', '>', ['b<c'], []),
    ('x = "a||b";', '|', '|', [''], []),
    ('x = "|\\foo|";', '|', '|', ['\\foo'], []),
    # delimiters pair up across strings, but not with those in comments
    ('x = "a|b" + "c|d";', '|', '|', ['b" + "c'], []),
    ('x = 1; // a|b\ny = "c|d|e";', '|', '|', ['d'], []),
    ('x = """\nab|\\x|cd\nef\n""";', '|', '|', ['\\x'], []),
])
def test_embedded_lexer_escapeinstr_delimiters(src, left, right, escapes, errors):
    tokens = list(LatexEmbeddedLexer(left, right, JavaLexer(), escapeinstr=True)
                  .get_tokens(src))
    assert [v for t, v in tokens if t is Token.Escape] == escapes
    assert [v for t, v in tokens if t is Token.Error] == errors
    # only the delimiters of the escapes are dropped
    assert ''.join(left + v + right if t is Token.Escape else v
                   for t, v in tokens) == src + '\n'

    # without the option, nothing is touched
    tokens = list(LatexEmbeddedLexer(left, right, JavaLexer()).get_tokens(src))
    assert ''.join(v for _, v in tokens) == src + '\n'
    assert all(t not in (Token.Escape, Token.Error) for t, _ in tokens)


def test_escape_token_is_escaped_without_escapeinside():
    # Token.Escape marks the verbatim LaTeX that LatexEmbeddedLexer produces.
    # Without `escapeinside` it can only come from the highlighted file.
    outfile = StringIO()
    LatexFormatter(nowrap=True).format(
        [(Token.Escape, '\\immediate\\write18{id}')], outfile)
    assert '\\write18' not in outfile.getvalue()
    assert r'\PYZbs{}write18' in outfile.getvalue()


def test_escape_token_stays_verbatim_with_escapeinside():
    outfile = StringIO()
    LatexFormatter(nowrap=True, escapeinside='||').format(
        [(Token.Escape, '$z^2$')], outfile)
    assert '$z^2$' in outfile.getvalue()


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


def test_texcomments_escapes_preprocessor_tokens():
    out = highlight('#include <type_traits>\n', CppLexer(),
                    LatexFormatter(texcomments=True))
    assert r'\PYZlt{}type\PYZus{}traits\PYZgt{}' in out


def test_texcomments_escapes_shebang():
    out = highlight('#!/usr/bin/env python_3\n', PythonLexer(),
                    LatexFormatter(texcomments=True))
    assert r'python\PYZus{}3' in out


def test_texcomments_keeps_comments_verbatim():
    out = highlight('// a_b\n', CppLexer(), LatexFormatter(texcomments=True))
    assert 'a_b' in out


@pytest.mark.parametrize('options, src, expected', [
    # math and escaped text in preprocessor directives are as in comments
    ({'mathescape': True}, '#define F $x^2$ a_b\n', r'F $x^2$ a\PYZus{}b'),
    ({'escapeinside': '||'}, '#define F |\\alpha| a_b\n', r'F \alpha a\PYZus{}b'),
    ({'texcomments': True, 'mathescape': True}, '#define F $x^2$ a_b\n',
     r'F $x^2$ a\PYZus{}b'),
])
def test_preprocessor_escapes_like_comments(options, src, expected):
    out = highlight(src, CppLexer(), LatexFormatter(**options))
    assert expected in out


def test_docclassoptions(tmp_path):
    def highlight_py(**options):
        return highlight('x = 1\n', PythonLexer(), LatexFormatter(**options))

    assert r'\documentclass{article}' in highlight_py(full=True)
    assert r'\documentclass[12pt,a4paper]{report}' in highlight_py(
        full=True, docclass='report', docclassoptions='12pt,a4paper')
    # only used for full documents
    assert 'documentclass' not in highlight_py(docclassoptions='12pt')

    # a comma-separated value needs -P, as -O splits on commas
    source = tmp_path / 'example.py'
    source.write_text('x = 1\n')
    output = tmp_path / 'example.tex'
    assert main(['pygmentize', '-l', 'python', '-f', 'latex', '-O', 'full=1',
                 '-P', 'docclassoptions=12pt,a4paper', '-o', str(output),
                 str(source)]) == 0
    assert r'\documentclass[12pt,a4paper]{article}' in output.read_text()
