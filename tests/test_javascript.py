"""
    Pygments JavaScript lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.formatters.latex import LatexEmbeddedLexer
from pygments.lexers.javascript import NodeConsoleLexer
from pygments.token import Token


@pytest.mark.parametrize('source', [
    '> a\n',
    '> a\n1\n',
    'Welcome\n> const a = 1\nundefined\n',
    '> a\n1\n> b\n2\n',
    '> a\n1\n2\n> b\n3\n4\n',
    '> if (true) {\n... console.log("x");\n... }\nx\nundefined\n',
    '> \nundefined\n',
    '> const π = "😀"\nundefined\n> π\n\'😀\'\n',
])
@pytest.mark.parametrize('newline', ['\n', '\r\n'])
def test_node_console_token_offsets(source, newline):
    # the offsets of the tokens are those in the whole session
    source = source.replace('\n', newline)
    position = 0
    for index, _token, value in NodeConsoleLexer().get_tokens_unprocessed(source):
        assert index == position
        position += len(value)
    assert position == len(source)


@pytest.mark.parametrize('protected', ['"@keep@"', '// @keep@', '/* @keep@ */'])
def test_node_console_embedded_escapes(protected):
    source = f'> {protected}\nundefined\n[ @\\textit{{1}}@, 2 ]\n'
    tokens = list(LatexEmbeddedLexer('@', '@', NodeConsoleLexer()).get_tokens(source))
    assert [value for token, value in tokens if token is Token.Escape] == [
        r'\textit{1}']
    assert ''.join(value for _token, value in tokens) == (
        f'> {protected}\nundefined\n[ \\textit{{1}}, 2 ]\n')
