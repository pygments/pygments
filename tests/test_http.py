"""
    Pygments HTTP lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.textfmts import HttpLexer
from pygments.token import Error, Keyword, String, Text


def lex(text, lexer=None):
    tokens = list((lexer or HttpLexer()).get_tokens_unprocessed(text))
    # the positions are those in the whole text
    position = 0
    for index, token, value in tokens:
        assert index == position
        assert token not in Error
        position += len(value)
    assert ''.join(value for _, _, value in tokens) == text
    return tokens


@pytest.mark.parametrize('newline', ['\n', '\r\n'])
@pytest.mark.parametrize('header', [
    'Content-Type: multipart/mixed; boundary=part',
    'Content-Type: multipart/mixed; boundary="part"',
    'Content-Type: multipart/mixed;\n boundary=part',
    'Content-Type: multipart/mixed; boundary=part\nX-Other: a\n boundary=wrong',
])
def test_multipart_body(newline, header):
    text = newline.join([
        'HTTP/1.1 200 OK',
        header.replace('\n', newline),
        '',
        'preamble',
        '--part',
        'Content-Type: application/json',
        '',
        '{"answer": false}',
        '--part--',
        '',
    ])
    tokens = lex(text)
    delimiters = [value for _, token, value in tokens
                  if token is String.Delimiter and value.startswith('--')]
    assert delimiters == ['--part' + newline, '--part--' + newline]
    assert any(token is Keyword.Constant and value == 'false'
               for _, token, value in tokens)


def test_nested_multipart_body():
    text = '\n'.join([
        'HTTP/1.1 200 OK',
        'Content-Type: multipart/mixed; boundary=outer',
        '',
        '--outer',
        'Content-Type: multipart/alternative;',
        ' boundary=inner',
        '',
        '--inner',
        'Content-Type: application/json',
        '',
        '{"answer": false}',
        '--inner--',
        '--outer--',
        '',
    ])
    tokens = lex(text)
    delimiters = [value for _, token, value in tokens
                  if token is String.Delimiter and value.startswith('--')]
    assert delimiters == ['--outer\n', '--inner\n', '--inner--\n', '--outer--\n']


def test_boundary_is_not_kept_for_the_next_text():
    lexer = HttpLexer()
    lex('HTTP/1.1 200 OK\nContent-Type: multipart/mixed; boundary=part\n\n'
        '--part\nContent-Type: application/json\n\n{"a": 1}\n--part--\n', lexer)
    tokens = lex('HTTP/1.1 200 OK\nX-Other: a\n\n--part\n', lexer)
    assert tokens[-1][1] is Text
    assert tokens[-1][2] == '--part\n'


@pytest.mark.parametrize('content_type', [
    'application/json; charset=utf-8',
    'application/vnd.example+json; charset=utf-8',
])
def test_parameters_of_the_content_type(content_type):
    tokens = lex(f'HTTP/1.1 200 OK\nContent-Type: {content_type}\n\n{{"a": false}}\n')
    assert any(token is Keyword.Constant and value == 'false'
               for _, token, value in tokens)
