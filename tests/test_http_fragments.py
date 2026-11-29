"""Tests for HTTP fragments and complete sessions."""

import pytest

from pygments.lexers.textfmts import HttpLexer
from pygments.token import Error, Literal, Name, Number, Operator, Text


@pytest.mark.parametrize('ending', ['\n', '\r\n', ''])
@pytest.mark.parametrize('headers', [
    'Host: example.org',
    'Accept:',
    'X-Trace : first:second',
    'Host: example.org\nAccept: text/plain',
    'X-Trace: first\n second',
    'Content-Type: application/json\n\n{"count": 3}',
    'Content-Type: text/plain\n\nplain body',
    'Content-Type: application/unknown\n\nplain body',
])
def test_header_fragment_matches_complete_request(headers, ending):
    text = headers.replace('\n', ending or '\n') + ending
    prefix = 'GET / HTTP/1.1' + (ending or '\n')
    lexer = HttpLexer()
    fragment = list(lexer.get_tokens_unprocessed(text))
    session = [(offset - len(prefix), token, value)
               for offset, token, value in lexer.get_tokens_unprocessed(prefix + text)
               if offset >= len(prefix)]
    assert fragment == session
    assert ''.join(value for _, _, value in fragment) == text
    assert all(token is not Error for _, token, _ in fragment)
    for offset, _, value in fragment:
        assert text[offset:offset + len(value)] == value


def test_header_fragment_body_delegation_and_reuse():
    lexer = HttpLexer()
    tokens = list(lexer.get_tokens_unprocessed(
        'Content-Type: application/json\n\n{"count": 3}'))
    assert any(token is Number.Integer and value == '3'
               for _, token, value in tokens)
    tokens = list(lexer.get_tokens_unprocessed('X-Trace: plain\n\n{"count": 3}'))
    assert tokens[-1][1:] == (Text, '{"count": 3}')


def test_header_fragment_without_final_newline():
    assert list(HttpLexer().get_tokens_unprocessed('Accept: text/plain')) == [
        (0, Name.Attribute, 'Accept'), (6, Text, ''),
        (6, Operator, ':'),
        (7, Text, ' '), (8, Literal, 'text/plain'), (18, Text, ''),
    ]


@pytest.mark.parametrize('text', ['', 'Host: example.org\n', 'Content-Type: text/plain\n'])
def test_header_fragments_do_not_change_guessing(text):
    assert HttpLexer.analyse_text(text) == 0.0


@pytest.mark.parametrize('prefix', [
    'GET / HTTP/1.1\n', 'HTTP/1.1 200 OK\n',
    'GET / HTTP/2\r\n', 'HTTP/3 204\r\n',
])
def test_complete_session_and_fragment_have_identical_headers(prefix):
    newline = '\r\n' if '\r\n' in prefix else '\n'
    fragment = newline.join(['X-Trace: first', '\tsecond', 'Accept:', '', 'body'])
    expected = list(HttpLexer().get_tokens_unprocessed(fragment))
    actual = [(offset - len(prefix), token, value)
              for offset, token, value in HttpLexer().get_tokens_unprocessed(prefix + fragment)
              if offset >= len(prefix)]
    assert actual == expected
    assert all(token is not Error for _, token, _ in actual)
