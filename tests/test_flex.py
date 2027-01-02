"""Tests for Flex scanner specifications."""

import pytest

from pygments import lex
from pygments.lexers.c_like import FlexLexer


@pytest.mark.parametrize('source', [
    '%%\n' + '\\a' * 40 + '!',
    '%{\n' + 'a' * 5000,
    '%%\n[' + 'a' * 5000,
    '%%\n"' + 'a' * 5000,
    '%%\nfoo {' + 'a' * 5000,
])
def test_incomplete_input_is_preserved(source):
    assert ''.join(value for _, value in lex(source, FlexLexer())).rstrip('\n') == source
