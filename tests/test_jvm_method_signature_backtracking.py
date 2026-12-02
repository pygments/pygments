"""
    Regression tests for quadratic backtracking in JVM & Thrift method rules.
"""

import time
import pytest

from pygments.lexers import get_lexer_by_name
from pygments.token import Name


LEXERS = [
    "java",
    "groovy",
    "gosu",
    "ceylon",
    "xtend",
    "sarl",
    "tea",
    "thrift",
]


@pytest.mark.parametrize("lexer_name", LEXERS)
@pytest.mark.parametrize("payload", ["a " * 15000, "a\n" * 8000])
def test_no_quadratic_backtracking(lexer_name, payload):
    lexer = get_lexer_by_name(lexer_name)
    start = time.monotonic()
    tokens = list(lexer.get_tokens(payload))
    elapsed = time.monotonic() - start
    assert tokens
    assert elapsed < 2.0


def test_method_signature_highlighting_preserved():
    java_tokens = list(
        get_lexer_by_name("java").get_tokens(
            "public static List<String> parseItems(int count) {}\n"
        )
    )
    assert (Name.Function, "parseItems") in java_tokens

    groovy_tokens = list(
        get_lexer_by_name("groovy").get_tokens(
            "public static String formatName(String first) {}\n"
        )
    )
    assert (Name.Function, "formatName") in groovy_tokens
