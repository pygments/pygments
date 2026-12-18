"""
    Pygments PHP lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest
from pygments.lexers.php import PhpLexer
from pygments.token import String


@pytest.fixture(scope="module")
def lexer():
    yield PhpLexer()


@pytest.mark.parametrize("text", (
    "<?php <<<A\nAB",
    "<?php <<<\"A\"\nAB",
    "<?php <<<A\nAB\nA;\n",
))
def test_heredoc_tokenization_preserves_text(lexer, text):
    tokens = list(lexer.get_tokens_unprocessed(text))
    assert "".join(value for _, _, value in tokens) == text


def test_heredoc_before_comma(lexer):
    text = "<?php f(<<<EOT\nEOTmore\nEOT, 1);\n"
    tokens = list(lexer.get_tokens_unprocessed(text))
    assert "".join(value for _, _, value in tokens) == text
    assert (text.index("EOT,"), String.Delimiter, "EOT") in tokens


def test_unterminated_heredoc_runs_to_end_of_input(lexer):
    text = "<?php <<<A\nAB"
    tokens = list(lexer.get_tokens_unprocessed(text))
    assert tokens[-1] == (10, String, "\nAB")


def test_unterminated_heredoc_consumes_following_text(lexer):
    text = "<?php <<<A\nAB" * 3
    tokens = list(lexer.get_tokens_unprocessed(text))
    assert "".join(value for _, _, value in tokens) == text
    assert tokens[-1] == (10, String, text[10:])
