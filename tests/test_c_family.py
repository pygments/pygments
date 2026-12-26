"""
    Pygments C family lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers import CLexer, CppLexer
from pygments.token import Name, Number, Punctuation, String, Whitespace


@pytest.mark.parametrize('lexer_class', [CLexer, CppLexer])
@pytest.mark.parametrize('content', ['ABCD', r'a\n', r"\'x", r'\x41'])
def test_character_constant_tokens(lexer_class, content):
    tokens = list(lexer_class().get_tokens(f"int tag = '{content}';"))

    assert tokens[-5:] == [
        (String.Char, "'"), (String.Char, content), (String.Char, "'"),
        (Punctuation, ';'), (Whitespace, '\n'),
    ]


def test_character_constant_keeps_adjacent_cpp_tokens():
    tokens = list(CppLexer().get_tokens("int tag = 'AB', count = 1'000;"))

    assert (String.Char, 'AB') in tokens
    assert (Name, 'count') in tokens
    assert (Number.Integer, "1'000") in tokens
