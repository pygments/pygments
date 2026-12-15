"""Console prompt transitions must preserve the transcript's text order."""

import pytest

from pygments.lexers.julia import JuliaConsoleLexer
from pygments.lexers.matlab import MatlabSessionLexer
from pygments.token import Generic


JULIA_TRANSCRIPTS = [
    'julia> x = 1\nhelp?> sin\n',
    'julia> x = 1\nshell> pwd\n',
    'julia> x = 1\nhelp?> sin\njulia> y = 2\n',
    'julia> x = 1\nshell> pwd\njulia> y = 2\n',
    'julia>',
    'julia> x = 1\njulia>',
    'julia>\noutput\njulia> x\n',
    'julia> x = 1\nERROR: no\nmore error\njulia> x\n',
]
MATLAB_TRANSCRIPTS = [
    '??? Error\nout\n>> x\n',
    '??? Error\nout\n',
    '??? Error\n',
    '??? First\n??? Second\nout\n>> x\n',
    '>> x\n??? Error\nout\n>> y\n',
    '>> f(...\n   x)\nans = 1\n',
    '>> \nans = 1\n',
    'ans = 1\n',
]


@pytest.mark.parametrize('text', JULIA_TRANSCRIPTS)
@pytest.mark.parametrize('processed', [False, True])
def test_julia_console_transcript_order(text, processed):
    lexer = JuliaConsoleLexer()
    if processed:
        tokens = list(lexer.get_tokens(text))
        expected = text if text.endswith('\n') else text + '\n'
        values = tokens
    else:
        tokens = list(lexer.get_tokens_unprocessed(text))
        expected = text
        values = [(kind, value) for _, kind, value in tokens]
    assert ''.join(value for _, value in values) == expected
    assert any(kind is Generic.Prompt for kind, _ in values)
    if 'ERROR: no' in text:
        assert ''.join(value for kind, value in values if kind is Generic.Error) == (
            'ERROR: no\nmore error\n'
        )


@pytest.mark.parametrize('text', MATLAB_TRANSCRIPTS)
@pytest.mark.parametrize('processed', [False, True])
def test_matlab_console_transcript_order(text, processed):
    lexer = MatlabSessionLexer()
    if processed:
        values = list(lexer.get_tokens(text))
    else:
        values = [
            (kind, value) for _, kind, value in lexer.get_tokens_unprocessed(text)
        ]
    assert ''.join(value for _, value in values) == text
    if '???' in text:
        assert ''.join(value for kind, value in values if kind is Generic.Traceback) == ''.join(
            line for line in text.splitlines(keepends=True) if line.startswith('???')
        )
