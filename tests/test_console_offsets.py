"""
    Console lexer offset tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers import get_lexer_by_name


@pytest.mark.parametrize('alias, text', [
    ('erl', '1> a.\na\n2> b.\nb\n3> '),
    ('erl', '1> \nok\n2> b.\n'),
    ('iex', 'iex(1)> :a\n:a\niex(2)> :b\n** (RuntimeError) no\niex(3)> '),
    ('iex', 'iex(1)> \nok\niex(2)> :b\n'),
    ('rbcon', 'irb(main):001:0> 1\n=> 1\nirb(main):002:0> 2\n=> 2\n'),
    ('rbcon', '>> \nok\n>> 2\n'),
    ('dylan-console', '? 1;\n=> 1\n? 2;\n=> 2\n'),
    ('dylan-console', '? \nok\n? 2;\n'),
    ('matlabsession', '>> a = 1\n\na =\n\n>> b\n??? Error\n>> '),
])
def test_offsets_match_the_input(alias, text):
    result = ''
    for index, _, value in get_lexer_by_name(alias).get_tokens_unprocessed(text):
        assert index == len(result)
        result += value
    assert result == text
