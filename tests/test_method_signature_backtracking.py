"""
    Pygments method signature backtracking tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    The "method name" rules of the C#, Nemerle and X++ lexers match a chain of
    whitespace-separated words (modifiers and the return type) followed by the
    method name and an opening parenthesis. If the chain is unbounded, every
    line start inside a long run of plain words rescans the rest of the run,
    which makes tokenization quadratic in the length of the input.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import time

import pytest

from pygments.lexers import get_lexer_by_name
from pygments.token import Name

# Large enough that quadratic behavior takes tens of seconds, while linear
# tokenization takes a second or two at most.
LENGTH = 30000

# Don't fail on slow machines: the quadratic behavior is far slower than this.
TIME_LIMIT_SECONDS = 10


@pytest.mark.parametrize('alias', ['csharp', 'nemerle', 'xpp'])
@pytest.mark.parametrize('unit', ['a\n', 'a '], ids=['lines', 'words'])
def test_long_run_of_words_is_tokenized_quickly(alias, unit):
    lexer = get_lexer_by_name(alias)
    text = (unit * LENGTH)[:LENGTH]

    start = time.time()
    tokens = list(lexer.get_tokens_unprocessed(text))
    elapsed = time.time() - start

    assert elapsed < TIME_LIMIT_SECONDS, \
        f'{alias} lexer took {elapsed:.1f}s to tokenize {LENGTH} characters'
    # The text must still round-trip.
    assert ''.join(value for _, _, value in tokens) == text


@pytest.mark.parametrize('code', [
    'public static\n    int Main(string[] args) { }\n',
    'public static int\n    Main(string[] args) { }\n',
    'public static int Main(string[] args) { }\n',
])
def test_csharp_method_name_is_still_highlighted(code):
    tokens = list(get_lexer_by_name('csharp').get_tokens(code))
    assert (Name.Function, 'Main') in tokens
