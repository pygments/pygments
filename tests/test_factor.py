"""
    Pygments Factor lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexers.factor import FactorLexer
from pygments.token import Error


def _lex(source):
    tokens = list(FactorLexer().get_tokens(source))
    assert not any(token is Error for token, _ in tokens)
    # every character is in a token
    assert ''.join(value for _, value in tokens) == source + '\n'


def test_slot_and_many_spaces_without_closing_brace():
    # used to take about a minute
    _lex('TUPLE: x\n{ 0' + ' ' * 4000)


def test_many_slots_without_closing_brace():
    # used to take about 40 seconds
    _lex('TUPLE: x\n' + '{ a b ' * 20000)
