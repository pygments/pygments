"""
    Pygments Terraform lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import time

from pygments.lexers.configs import TerraformLexer
from pygments.token import Name, Punctuation


def test_bare_word_is_a_single_token():
    """A bare word is one Name token, not one Error token per character."""
    lexer = TerraformLexer()
    tokens = list(lexer.get_tokens_unprocessed('provider = aws\n'))
    assert (11, Name, 'aws') in tokens
    assert not any(token is Name.Error for _, token, _ in tokens)


def test_long_bare_word_is_tokenized_quickly():
    """A long bare word must not take quadratic time.

    The block and assignment rules consume a word and then require '{' or '='
    after it.  On a long word with neither, every rule backtracked through the
    whole word, and because no rule matched the word itself the lexer advanced
    one character at a time and paid that cost again, so a 20,000 character
    word took over ten seconds.  The bound matches the other timing tests in
    the suite; the fixed lexer needs milliseconds.
    """
    lexer = TerraformLexer()
    payload = 'a' * 20000 + '\n'
    start = time.time()
    tokens = list(lexer.get_tokens(payload))
    elapsed = time.time() - start
    assert ''.join(value for _, value in tokens) == payload
    assert elapsed < 2.0, f'tokenization took {elapsed:.1f}s'


def test_minus_sign_is_not_part_of_a_name():
    """A minus is an operator, and a dash stays inside a name."""
    lexer = TerraformLexer()
    tokens = list(lexer.get_tokens_unprocessed('count = length - 1\n'))
    assert (15, Punctuation, '-') in tokens
    assert not any(token is Name for pos, token, value in tokens
                   if value == '-')

    tokens = list(lexer.get_tokens_unprocessed('foo-bar = 1\n'))
    assert (0, Name.Attribute, 'foo-bar') in tokens


def test_long_dash_run_is_tokenized_quickly():
    """A long run of dashes must not take quadratic time.

    The block and assignment rules scan a whole word before they fail, and
    with a leading dash the word rules no longer match the run themselves.
    """
    lexer = TerraformLexer()
    payload = '-' * 20000 + '\n'
    start = time.time()
    tokens = list(lexer.get_tokens(payload))
    elapsed = time.time() - start
    assert ''.join(value for _, value in tokens) == payload
    assert elapsed < 2.0, f'tokenization took {elapsed:.1f}s'
