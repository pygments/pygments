"""
    Tests for the Hare lexer
    ~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.hare import HareLexer
from pygments.token import Name, Number, Operator


def tokens(text):
    return [(ttype, value)
            for _, ttype, value in HareLexer().get_tokens_unprocessed(text)]


@pytest.mark.parametrize('literal', [
    '0b0',
    '0b1010',
    '0b1010_1010',
    '0b1u',
    '0b1u8',
    '0b1i32',
    '0b1z',
])
def test_binary_literal(literal):
    # The literal, including any type suffix, is a single binary number token.
    assert tokens(literal) == [(Number.Bin, literal)]


def test_binary_literal_before_operator():
    assert tokens('0b1|0b10') == [
        (Number.Bin, '0b1'),
        (Operator, '|'),
        (Number.Bin, '0b10'),
    ]


@pytest.mark.parametrize('text', ['0b', '0b2', '0bfoo'])
def test_not_a_binary_literal(text):
    # Without binary digits the text stays an integer and an identifier.
    assert tokens(text) == [(Number.Integer, '0'), (Name, text[1:])]
