"""
    Pygments PostgreSQL delegated token offset tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.sql import (PostgresLexer, PlPgsqlLexer, PsqlRegexLexer,
                                 PostgresConsoleLexer)
from pygments.token import Error, Generic, Keyword


LEXERS = [PostgresLexer, PlPgsqlLexer, PsqlRegexLexer]


def assert_source_positions(text, tokens):
    cursor = 0
    for index, _, value in tokens:
        assert index == cursor
        assert text[index:index + len(value)] == value
        cursor += len(value)
    assert cursor == len(text)


@pytest.mark.parametrize('lexer_class', LEXERS)
@pytest.mark.parametrize('tag', ['', 'body'])
@pytest.mark.parametrize('language_first', [False, True])
@pytest.mark.parametrize('body', ['SELECT 42', '\nSELECT\n42\n'])
def test_function_body_absolute_offsets(lexer_class, tag, language_first, body):
    prefix = '-- π\nCREATE FUNCTION f() RETURNS integer '
    if language_first:
        text = f"{prefix}LANGUAGE sql AS ${tag}${body}${tag}$;\n"
    else:
        text = f"{prefix}AS ${tag}${body}${tag}$ LANGUAGE sql;\n"
    tokens = list(lexer_class().get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    assert all(ttype is not Error for _, ttype, _ in tokens)
    assert (text.index('SELECT'), Keyword, 'SELECT') in tokens
    assert_source_positions(text, tokens)


@pytest.mark.parametrize('lexer_class', LEXERS)
def test_do_body_absolute_offsets(lexer_class):
    text = 'DO $body$BEGIN\nNULL;\nEND;$body$;\n'
    tokens = list(lexer_class().get_tokens_unprocessed(text))
    assert_source_positions(text, tokens)


@pytest.mark.parametrize('lexer_class', LEXERS)
@pytest.mark.parametrize('text', ['SELECT $body$hello$body$;\n', 'SELECT $$$$;\n'])
def test_non_delegated_string_offsets(lexer_class, text):
    assert_source_positions(text, list(lexer_class().get_tokens_unprocessed(text)))


def test_multiple_function_bodies():
    text = ('CREATE FUNCTION f() RETURNS integer AS $$SELECT 1$$ LANGUAGE sql;\n'
            'CREATE FUNCTION g() RETURNS integer AS $$SELECT 2$$ LANGUAGE sql;\n')
    assert_source_positions(text, list(PostgresLexer().get_tokens_unprocessed(text)))


def test_console_prompts_stay_on_body_lines():
    text = ('db=> CREATE FUNCTION f() RETURNS integer AS $body$\n'
            'db$> SELECT 42\n'
            'db$> $body$ LANGUAGE sql;\n')
    tokens = list(PostgresConsoleLexer().get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    assert [value for _, ttype, value in tokens if ttype is Generic.Prompt] == [
        'db=>', 'db$>', 'db$>']
    assert_source_positions(text, tokens)
