"""
    GAP console lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers import GAPConsoleLexer
from pygments.token import Generic


@pytest.mark.parametrize('text', [
    'gap> ',
    'gap> 1;\n1\ngap> ',
    'brk> ',
    'gap> x:=\n> 1;\nError, no\nbrk> x;\n1\n',
])
def test_offsets_match_the_input(text):
    result = ''
    for index, _, value in GAPConsoleLexer().get_tokens_unprocessed(text):
        assert index == len(result)
        result += value
    assert result == text


def test_prompt_without_code_at_the_end():
    tokens = list(GAPConsoleLexer(ensurenl=False).get_tokens('1;\ngap> '))
    assert tokens[-1] == (Generic.Prompt, 'gap> ')
