"""Tests for configurable shell session prompts."""
import pytest

from pygments import highlight
from pygments.formatters import HtmlFormatter
from pygments.lexers.shell import BashSessionLexer
from pygments.token import Generic, Name
from pygments.util import OptionError


@pytest.mark.parametrize('prompt, pattern', [
    ('~/$ ', r'^[~/][^$]*\$ '),
    ('/etc$ ', r'^[~/][^$]*\$ '),
    ('build> ', r'build> '),
    ('λ ', r'λ '),
    ('host:dir$ ', r'(host):(dir)\$ '),
    ('xx> ', r'(x)\1> '),
    ('job> ', r'(?i)JOB> '),
])
def test_custom_prompt(prompt, pattern):
    source = prompt + 'echo "$HOME"\nplain output\n'
    tokens = list(BashSessionLexer(prompt_filter=pattern).get_tokens_unprocessed(source))
    assert tokens[0] == (0, Generic.Prompt, prompt)
    assert any(t is Name.Builtin and v == 'echo' for _, t, v in tokens)
    assert tokens[-1] == (len(prompt) + len('echo "$HOME"\n'), Generic.Output, 'plain output\n')
    assert ''.join(v for _, _, v in tokens) == source
    assert all(source[i:i + len(v)] == v for i, _, v in tokens)


def test_custom_prompt_replaces_default():
    source = '$ echo output\nlog job> still output\njob> echo yes\n'
    tokens = list(BashSessionLexer(prompt_filter=r'job> ').get_tokens_unprocessed(source))
    assert [v for _, t, v in tokens if t is Generic.Prompt] == ['job> ']
    assert [v for _, t, v in tokens if t is Generic.Output] == source.splitlines(True)[:2]


def test_custom_prompt_continuation():
    source = 'job> echo \\\n> "$HOME"\noutput\n'
    tokens = list(BashSessionLexer(prompt_filter=r'job> ').get_tokens_unprocessed(source))
    assert [v for _, t, v in tokens if t is Generic.Prompt] == ['job> ', '> ']
    assert ''.join(v for _, _, v in tokens) == source


def test_custom_prompt_virtualenv():
    source = '(env) job> echo yes\nyes\n'
    tokens = list(BashSessionLexer(prompt_filter=r'job> ').get_tokens_unprocessed(source))
    assert [v for _, t, v in tokens if t is Generic.Prompt.VirtualEnv] == ['(env)']
    assert [v for _, t, v in tokens if t is Generic.Prompt] == ['job> ']
    assert ''.join(v for _, _, v in tokens) == source


@pytest.mark.parametrize('pattern', ['[', 123, None, b'job> '])
def test_invalid_custom_prompt(pattern):
    with pytest.raises(OptionError):
        BashSessionLexer(prompt_filter=pattern)


@pytest.mark.parametrize('pattern', [r'', r'(?=echo)', r'x*'])
def test_empty_custom_prompt_does_not_classify_output(pattern):
    source = 'echo plain output\n'
    assert list(BashSessionLexer(prompt_filter=pattern).get_tokens_unprocessed(source)) == [
        (0, Generic.Output, source)]


def test_custom_prompt_html():
    result = highlight('job> echo hi\nhi\n', BashSessionLexer(prompt_filter='job> '), HtmlFormatter(nowrap=True))
    assert '<span class="gp">job&gt; </span>' in result
    assert '<span class="nb">echo</span>' in result
    assert '<span class="go">hi' in result


def test_custom_prompt_multiple_commands():
    source = 'job> echo first\nfirst\njob> echo second\nsecond\n'
    tokens = list(BashSessionLexer(prompt_filter='job> ').get_tokens_unprocessed(source))
    assert [v for _, t, v in tokens if t is Generic.Prompt] == ['job> ', 'job> ']
    assert [v for _, t, v in tokens if t is Generic.Output] == ['first\n', 'second\n']
    assert ''.join(v for _, _, v in tokens) == source
    assert all(source[i:i + len(v)] == v for i, _, v in tokens)


def test_prompt_option_does_not_change_other_instances():
    source = '$ echo normal\nnormal\n'
    before = list(BashSessionLexer().get_tokens_unprocessed(source))
    BashSessionLexer(prompt_filter='job> ')
    assert list(BashSessionLexer().get_tokens_unprocessed(source)) == before


def test_custom_prompt_highlight_without_final_newline():
    tokens = list(BashSessionLexer(prompt_filter='job> ').get_tokens('job> echo hi'))
    assert tokens[0] == (Generic.Prompt, 'job> ')
    assert ''.join(v for _, v in tokens) == 'job> echo hi\n'
