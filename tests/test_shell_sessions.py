"""
    Shell session prompt tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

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


# The snippets cannot check the offsets of the tokens.
@pytest.mark.parametrize('lexer_cls,prompt', SESSIONS)
@pytest.mark.parametrize('previous_output', ['', 'previous result\n'])
def test_virtualenv_prompt_keeps_its_position(lexer_cls, prompt, previous_output):
    text = previous_output + '(my env) ' + prompt + 'echo result\n'
    tokens = list(lexer_cls().get_tokens_unprocessed(text))
    assert [value for _, token, value in tokens
            if token is Generic.Prompt.VirtualEnv] == ['(my env) ']
    position = 0
    for index, _, value in tokens:
        assert index == position
        position += len(value)
    assert ''.join(value for _, _, value in tokens) == text


@pytest.mark.parametrize('lexer_cls,prompt', SESSIONS)
def test_single_prompt(lexer_cls, prompt):
    text = prompt + 'echo one\noutput\n' + prompt + 'echo two\n'

    def count_prompts(lexer):
        return sum(1 for _, token, _ in lexer.get_tokens_unprocessed(text)
                   if token is Generic.Prompt)

    assert count_prompts(lexer_cls()) == 2
    # the second prompt is a line of the output
    lexer = lexer_cls(single_prompt=True)
    assert count_prompts(lexer) == 1
    tokens = list(lexer.get_tokens_unprocessed(text))
    assert tokens[-1][1:] == (Generic.Output, prompt + 'echo two\n')
    assert ''.join(value for _, _, value in tokens) == text
