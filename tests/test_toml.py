"""
    TOML lexer tests
    ~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers import TOMLLexer
from pygments.token import String, Whitespace


@pytest.mark.parametrize('gap', [' \t\n', '\n    ', '  \n \t\n\n  '])
def test_line_ending_backslash(gap):
    # Use escapes so the significant trailing spaces survive editor cleanup.
    text = 'key = """one\\' + gap + 'two"""\n'
    tokens = list(TOMLLexer().get_tokens(text))
    assert ''.join(value for _, value in tokens) == text
    i = tokens.index((String.Escape, '\\'))
    assert tokens[i + 1:i + 3] == [(Whitespace, gap), (String.Double, 'two')]


def test_escaped_backslash_preserves_whitespace():
    text = 'key = """one\\\\  \n  two"""\n'
    tokens = list(TOMLLexer().get_tokens(text))
    assert (String.Escape, '\\\\') in tokens
    assert (String.Double, '  \n  two') in tokens
