"""
    Pygments shell session lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers import BashSessionLexer


@pytest.mark.parametrize('text', [
    '$ ls\noutput without newline',
    '$ echo hi',
    'output without a prompt or newline',
])
def test_unterminated_last_line(text):
    tokens = list(BashSessionLexer().get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
