"""
    Pygments LilyPond lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import time

from pygments.lexers.lilypond import LilyPondLexer
from pygments.token import Name


def test_lvalue_with_dotted_path():
    """An assignment to a nested alist key highlights every name segment."""
    lexer = LilyPondLexer()
    tokens = list(lexer.get_tokens_unprocessed(
        'myAlist.my-key.my-nested-key = 1\n'))
    assert (0, Name.Lvalue, 'myAlist') in tokens
    assert (8, Name.Lvalue, 'my-key') in tokens
    assert (15, Name.Lvalue, 'my-nested-key') in tokens


def test_long_name_run_is_tokenized_quickly():
    """A long run of name characters with no '=' must not take quadratic time.

    The lvalue rule asserts that the name is followed by a dotted path and an
    equals sign.  When the line never contains an equals sign, every
    backtracking step of the name match used to re-scan the rest of the line,
    so a 20,000 character line took more than six seconds.  The fixed rule
    needs milliseconds; the bound matches the other timing tests in the test
    suite.
    """
    lexer = LilyPondLexer()
    payload = 'a' * 20000 + '\n'
    start = time.time()
    tokens = list(lexer.get_tokens(payload))
    elapsed = time.time() - start
    assert ''.join(value for _, value in tokens) == payload
    assert elapsed < 2.0, f'tokenization took {elapsed:.1f}s'
