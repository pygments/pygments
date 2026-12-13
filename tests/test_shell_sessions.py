"""
    Shell session prompt and output tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers.shell import (
    BashSessionLexer, MSDOSSessionLexer, PowerShellSessionLexer, TcshSessionLexer,
)
from pygments.token import Generic


SESSIONS = [
    (BashSessionLexer, '$ '),
    (MSDOSSessionLexer, 'C:\\>'),
    (PowerShellSessionLexer, 'PS> '),
    (TcshSessionLexer, 'host> '),
]


@pytest.mark.parametrize('lexer_cls,prompt', SESSIONS)
@pytest.mark.parametrize('output', ['plain result\n', '(cached) result\n', '(notice)\n'])
def test_output_is_not_a_virtualenv_prompt(lexer_cls, prompt, output):
    text = prompt + 'echo result\n' + output
    tokens = list(lexer_cls().get_tokens_unprocessed(text))
    assert ''.join(value for _, token, value in tokens
                   if token is Generic.Output) == output
    assert not any(token in Generic.Prompt.VirtualEnv for _, token, _ in tokens)
    assert ''.join(value for _, _, value in tokens) == text


@pytest.mark.parametrize('lexer_cls,prompt', SESSIONS)
@pytest.mark.parametrize('previous_output', ['', 'previous result\n'])
def test_virtualenv_prompt_keeps_its_position(lexer_cls, prompt, previous_output):
    text = previous_output + '(my env) ' + prompt + 'echo result\n'
    tokens = list(lexer_cls().get_tokens_unprocessed(text))
    assert [value for _, token, value in tokens
            if token is Generic.Prompt.VirtualEnv] == ['(my env)']
    position = 0
    for index, _, value in tokens:
        assert index == position
        position += len(value)
    assert ''.join(value for _, _, value in tokens) == text


def test_parenthesized_tcsh_primary_prompt():
    text = '(any)> ls -lh\n'
    tokens = list(TcshSessionLexer().get_tokens_unprocessed(text))
    assert [value for _, token, value in tokens
            if token is Generic.Prompt] == ['(any)>']
    assert not any(token in Generic.Prompt.VirtualEnv for _, token, _ in tokens)
    assert ''.join(value for _, _, value in tokens) == text


def test_unrecognized_bash_prompt_keeps_virtualenv_prefix_as_output():
    text = '(venv) ➜ dir git:(main) ls\n'
    tokens = list(BashSessionLexer().get_tokens_unprocessed(text))
    assert tokens == [(0, Generic.Output, text)]
