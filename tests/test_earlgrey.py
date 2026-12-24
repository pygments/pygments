"""
    Earl Grey lexer tests
    ~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import time

import pytest

from pygments.lexers import EarlGreyLexer
from pygments.token import Token


@pytest.fixture(scope='module')
def lexer():
    yield EarlGreyLexer()


@pytest.mark.parametrize('text', [
    # A long import-path component not followed by whitespace, ';' or
    # ',' used to be repartitioned between the directory and final
    # component groups in exponentially many ways: 25 characters took
    # over five seconds.
    ' .' + 'a' * 10000 + '!',
    # A long name with no '%' on the line used to be shortened one
    # character at a time, rescanning the line after each step.
    'a' * 10000 + '!',
    ' .' + 'a' * 10000 + ' %',
])
def test_long_name_running_time(lexer, text):
    start = time.time()
    list(lexer.get_tokens(text))
    assert time.time() - start < 2.0


def test_import_path_tokens(lexer):
    assert list(lexer.get_tokens(' ./variable/greatness/file\n')) == [
        (Token.Text, ' '),
        (Token.Text.Whitespace, './variable/greatness/'),
        (Token.Text, 'file'),
        (Token.Text.Whitespace, '\n'),
    ]


def test_dbs_tokens(lexer):
    assert list(lexer.get_tokens('foo-bar %\n')) == [
        (Token.Name.Tag, 'foo-bar'),
        (Token.Text.Whitespace, ' '),
        (Token.Operator.DBS, '%'),
        (Token.Text.Whitespace, '\n'),
    ]
