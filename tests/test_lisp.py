"""
    Pygments Lisp lexers tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import signal

import pytest

from pygments.lexers.lisp import CommonLispLexer, EmacsLispLexer
from pygments.token import Name, Whitespace


def _raise_timeout(signum, frame):
    raise TimeoutError('lexing did not finish within 5 seconds')


@pytest.mark.parametrize('lexer_class', [CommonLispLexer, EmacsLispLexer])
def test_star_symbol_with_dots(lexer_class):
    # A '.' may continue a symbol, so a run of dots is a single token. These
    # short runs tokenize correctly either way; the long run below is the one
    # that exposes the cost of an ambiguous constituent pattern.
    lexer = lexer_class()

    text = '*' + '.' * 20
    assert list(lexer.get_tokens(text)) == [
        (Name.Variable, text),
        (Whitespace, '\n'),
    ]

    text = '*' + '.' * 20 + '*'
    assert list(lexer.get_tokens(text)) == [
        (Name.Variable.Global, text),
        (Whitespace, '\n'),
    ]


@pytest.mark.skipif(not hasattr(signal, 'SIGALRM'),
                    reason='needs SIGALRM to bound the run time')
@pytest.mark.parametrize('lexer_class', [CommonLispLexer, EmacsLispLexer])
def test_star_symbol_with_long_dot_run(lexer_class):
    # When a '.' can be matched by two branches of the constituent pattern,
    # this unterminated run has 2**64 ways to split and the lexer never
    # returns (issue #3226). The alarm turns a regression into a failure
    # instead of a hanging test run.
    text = '*' + '.' * 64
    previous = signal.signal(signal.SIGALRM, _raise_timeout)
    signal.alarm(5)
    try:
        tokens = list(lexer_class().get_tokens(text))
    finally:
        signal.alarm(0)
        signal.signal(signal.SIGALRM, previous)
    assert tokens == [
        (Name.Variable, text),
        (Whitespace, '\n'),
    ]
