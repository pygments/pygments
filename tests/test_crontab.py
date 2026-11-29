"""
    Pygments crontab lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest

from pygments.lexers import find_lexer_class_for_filename, get_lexer_by_name
from pygments.lexers.crontab import CrontabLexer
from pygments.token import Comment, Error, Keyword, Name, Number, Punctuation, String


@pytest.mark.parametrize('source', [
    '* * * * * echo hi\n',
    '\t*/5\t0-23/2\t1,15\tJan,DEC\tmon-fri\tcommand\n',
    '@reboot /path/start\n',
    '@annually root /path/system-job\n',
    '-~ 0 * * * /path/job\n',
    '# comment\n\n  # indented\n',
    'MAILTO = "ops@example.invalid" # still part of the value\n',
    '0 0 * * * echo quoted%stdin%more\n',
    '0 0 * * * echo \\%literal\n',
    '* * * *\n@unknown command\n',
    '* * * * * echo trailing\\',
    '@daily echo no final newline',
])
def test_roundtrip_and_offsets(source):
    tokens = list(CrontabLexer().get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
    assert all(source[index:index + len(value)] == value for index, _, value in tokens)
    assert not any(token in Error for _, token, _ in tokens)


@pytest.mark.parametrize('alias', ['cron', 'crontab'])
def test_alias(alias):
    assert isinstance(get_lexer_by_name(alias), CrontabLexer)


@pytest.mark.parametrize('filename', ['crontab', 'jobs.crontab'])
def test_filename(filename):
    assert find_lexer_class_for_filename(filename) is CrontabLexer


def test_schedule_and_command_boundary():
    tokens = list(CrontabLexer().get_tokens_unprocessed('*/5 1-3 2,4 Jan MON-FRI echo hello world\n'))
    assert [value for _, token, value in tokens if token is Number.Integer] == ['5', '1', '3', '2', '4']
    assert [value for _, token, value in tokens if token is Name.Constant] == ['Jan', 'MON', 'FRI']
    assert [value for _, token, value in tokens if token is String] == ['echo hello world']


def test_environment_is_not_shell():
    tokens = list(CrontabLexer().get_tokens_unprocessed('MAILTO = "mail" # value, not comment\n'))
    assert [value for _, token, value in tokens if token is Name.Variable] == ['MAILTO']
    assert [value for _, token, value in tokens if token is String] == ['"mail" # value, not comment']
    assert not any(token in Comment for _, token, _ in tokens)


@pytest.mark.parametrize('shortcut', ['reboot', 'yearly', 'annually', 'monthly', 'weekly', 'daily', 'midnight', 'hourly'])
@pytest.mark.parametrize('quiet', ['', '-'])
def test_shortcut(shortcut, quiet):
    tokens = list(CrontabLexer().get_tokens_unprocessed(f'{quiet}@{shortcut} echo hi\n'))
    assert (len(quiet), Keyword, '@' + shortcut) in tokens
    assert any(token is String and value == 'echo hi' for _, token, value in tokens)


@pytest.mark.parametrize('prefix', ['* * * * * ', '@daily '])
def test_system_username_not_guessed(prefix):
    tokens = list(CrontabLexer().get_tokens_unprocessed(prefix + 'root /path/job\n'))
    assert [value for _, token, value in tokens if token is String] == ['root /path/job']


@pytest.mark.parametrize('slashes', range(8))
def test_command_percent_backslash_parity(slashes):
    command = 'echo ' + '\\' * slashes + '%tail'
    tokens = list(CrontabLexer().get_tokens_unprocessed('* * * * * ' + command + '\n'))
    assert any(token is Punctuation and value == '%' for _, token, value in tokens) == (slashes % 2 == 0)
    assert any(token is String.Other and value == 'tail' for _, token, value in tokens) == (slashes % 2 == 0)


def test_percent_inside_quotes_and_stdin():
    source = '* * * * * printf "hello%input%next"\n# new job comment\n@daily echo ok\n'
    tokens = list(CrontabLexer().get_tokens_unprocessed(source))
    assert [value for _, token, value in tokens if token is String.Other] == ['input', 'next"']
    assert any(token is Comment.Single and value == '# new job comment' for _, token, value in tokens)
    assert any(token is Keyword and value == '@daily' for _, token, value in tokens)


@pytest.mark.parametrize('slashes', range(8))
def test_stdin_percent_escaping(slashes):
    source = '* * * * * echo%data' + '\\' * slashes + '%tail\n'
    tokens = list(CrontabLexer().get_tokens_unprocessed(source))
    separators = [value for _, token, value in tokens if token is Punctuation and value == '%']
    assert len(separators) == (2 if slashes == 0 else 1)


@pytest.mark.parametrize('source', [
    '* * * * * echo%' + '\\' * 100000 + '\n',
    '* * * * * echo ' + '\\' * 100000 + '%stdin\n',
    '0 ' * 100000 + '\n',
])
def test_long_inputs(source):
    tokens = list(CrontabLexer().get_tokens_unprocessed(source))
    assert ''.join(value for _, _, value in tokens) == source
