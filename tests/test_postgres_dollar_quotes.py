"""
    Pygments PostgreSQL dollar-quoted string tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.sql import (PostgresLexer, PlPgsqlLexer, PsqlRegexLexer,
                                 PostgresConsoleLexer)
from pygments.token import Error, Generic, Keyword, String


LEXERS = [PostgresLexer, PlPgsqlLexer, PsqlRegexLexer]


@pytest.mark.parametrize('lexer_class', LEXERS)
@pytest.mark.parametrize('tag, other', [('Tag', 'tag'), ('tag', 'TAG'),
                                       ('_A1', '_a1'), ('Ä', 'ä')])
@pytest.mark.parametrize('multiline', [False, True])
def test_dollar_tags_are_case_sensitive(lexer_class, tag, other, multiline):
    # A differently cased delimiter is literal text, not the end of the string.
    separator = '\n' if multiline else ' '
    body = f"alpha{separator}${other}${separator}beta"
    text = f"SeLeCt ${tag}${body}${tag}$; SELECT 1;"
    tokens = list(lexer_class().get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    assert all(ttype is not Error for _, ttype, _ in tokens)
    assert [value for _, ttype, value in tokens if ttype is String.Delimiter] == [tag, tag]
    assert (text.index(body), String, body) in tokens
    assert (0, Keyword, 'SeLeCt') in tokens
    assert (text.rindex('SELECT'), Keyword, 'SELECT') in tokens


@pytest.mark.parametrize('lexer_class', LEXERS)
@pytest.mark.parametrize('tag, body', [('', 'alpha $Tag$ beta'),
                                      ('Tag', 'alpha'), ('Tag', '')])
def test_existing_dollar_quoted_strings(lexer_class, tag, body):
    text = f"SELECT ${tag}${body}${tag}$; SELECT 1;"
    tokens = list(lexer_class().get_tokens_unprocessed(text))
    assert ''.join(value for _, _, value in tokens) == text
    assert all(ttype is not Error for _, ttype, _ in tokens)
    assert [value for _, ttype, value in tokens if ttype is String.Delimiter] == [tag, tag]
    assert (text.index(body) if body else len(f"SELECT ${tag}$"), String, body) in tokens
    assert (text.rindex('SELECT'), Keyword, 'SELECT') in tokens


def test_console_dollar_tag_case():
    text = 'db=> SELECT $Tag$alpha $tag$ beta$Tag$;\n'
    tokens = list(PostgresConsoleLexer().get_tokens(text))
    assert (Generic.Prompt, 'db=>') in tokens
    assert (String, 'alpha $tag$ beta') in tokens
    assert [value for ttype, value in tokens if ttype is String.Delimiter] == ['Tag', 'Tag']
    assert ''.join(value for _, value in tokens) == text


def test_dollar_quote_language_delegation():
    text = ('CREATE FUNCTION f() RETURNS text AS '
            '$Outer$SELECT \'$outer$\';$Outer$ LANGUAGE sql; SELECT 1;')
    tokens = list(PostgresLexer().get_tokens(text))
    assert (String.Single, '$outer$') in tokens
    assert [value for ttype, value in tokens if ttype is String.Delimiter] == ['Outer', 'Outer']
    assert (Keyword, 'SELECT') in tokens
    assert ''.join(value for _, value in tokens) == text + '\n'
