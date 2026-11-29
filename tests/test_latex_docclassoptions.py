"""LaTeX document-class option regression tests."""

import pytest

from pygments import highlight
from pygments.cmdline import main
from pygments.formatters import LatexFormatter
from pygments.lexers import PythonLexer


@pytest.mark.parametrize('docclass', ['article', 'report', 'book'])
@pytest.mark.parametrize('options', ['12pt', '11pt,a4paper', '12pt,twocolumn'])
def test_document_class_options(docclass, options):
    result = highlight('print(42)\n', PythonLexer(), LatexFormatter(
        full=True, docclass=docclass, docclassoptions=options))
    assert rf'\documentclass[{options}]{{{docclass}}}' in result
    assert result.count(r'\documentclass') == 1
    assert r'\begin{Verbatim}' in result


@pytest.mark.parametrize('full', [False, True])
@pytest.mark.parametrize('options', ['', '12pt'])
def test_unchanged_default_or_fragment(full, options):
    baseline = highlight('print(42)\n', PythonLexer(), LatexFormatter(full=full))
    actual = highlight('print(42)\n', PythonLexer(), LatexFormatter(
        full=full, docclassoptions=options))
    if not full or not options:
        assert actual == baseline
    else:
        assert actual == baseline.replace(r'\documentclass{article}',
                                          r'\documentclass[12pt]{article}')


def test_options_with_encoding_and_preamble():
    result = highlight('print(42)\n', PythonLexer(), LatexFormatter(
        full=True, encoding='utf-8', docclass='report', docclassoptions='12pt',
        preamble=r'\usepackage{amsmath}', title='Example'))
    assert isinstance(result, bytes)
    assert rb'\documentclass[12pt]{report}' in result
    assert rb'\usepackage{amsmath}' in result
    assert rb'\section*{Example}' in result


def test_command_line_options(tmp_path):
    source = tmp_path / 'example.py'
    output = tmp_path / 'example.tex'
    source.write_text('print(42)\n')
    assert main(['pygmentize', '-l', 'python', '-f', 'latex', '-O',
                 'full=True,docclass=report,docclassoptions=12pt',
                 '-o', str(output), str(source)]) == 0
    assert r'\documentclass[12pt]{report}' in output.read_text()
