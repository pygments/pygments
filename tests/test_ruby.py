"""
    Basic RubyLexer Test
    ~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-2020 by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pytest
from pygments.token import Error, Name, Generic, String, Number
from pygments.lexers.ruby import RubyLexer, RubyConsoleLexer


@pytest.fixture(scope='module')
def lexer():
    yield RubyLexer()


@pytest.mark.parametrize(
    'method_name',
    (
        # Bare, un-scoped method names
        'a', 'A', 'z', 'Z', 'は', '\u0080', '\uffff',
        'aは0_', 'はA__9', '\u0080はa0_', '\uffff__99Z',

        # Method names with trailing characters
        'aは!', 'はz?', 'はa=',

        # Scoped method names
        'self.a', 'String.は_', 'example.AZ09_!',

        # Operator overrides
        '+', '+@', '-', '-@', '!', '!@', '~', '~@',
        '*', '**', '/', '%', '&', '^', '`',
        '<=>', '<', '<<', '<=', '>', '>>', '>=',
        '==', '!=', '===', '=~', '!~',
        '[]', '[]=',
    )
)
def test_positive_method_names(lexer, method_name):
    """Validate positive method name parsing."""

    text = 'def ' + method_name
    assert list(lexer.get_tokens(text))[-2] == (Name.Function, method_name.rpartition('.')[2])


@pytest.mark.parametrize('method_name', ('1', '_', '<>', '<<=', '>>=', '&&', '||', '==?', '==!', '===='))
def test_negative_method_names(lexer, method_name):
    """Validate negative method name parsing."""

    text = 'def ' + method_name
    assert list(lexer.get_tokens(text))[-2] != (Name.Function, method_name)


def test_unterminated_heredoc_not_duplicated(lexer):
    """An unterminated heredoc must not re-lex (and thus duplicate) its body.

    Regression test for issue #2998: when a heredoc's terminator is never
    found (e.g. a truncated snippet), the callback emitted the remaining
    lines as ``Error`` tokens but did not advance ``ctx.pos``.  Resetting
    ``ctx.end`` to the full length then caused the main loop to re-lex the
    same text, so the heredoc body appeared twice in the output.
    """
    text = (
        'exec_query(<<-end_sql)\n'
        '  SELECT a.attname\n'
        '  FROM pg_attribute a'
    )
    tokens = list(lexer.get_tokens(text))
    output = ''.join(value for _, value in tokens)

    # Every input character is preserved exactly once (get_tokens appends a
    # trailing newline), i.e. nothing is duplicated.
    assert output == text + '\n'
    assert output.count('SELECT a.attname') == 1

    # The unterminated body is reported as Error, not silently re-lexed.
    error_values = [value for token, value in tokens if token is Error]
    assert error_values == ['  SELECT a.attname\n', '  FROM pg_attribute a\n']


@pytest.mark.parametrize('version', [
    'ruby-1.9.2-p180', '3.3.0', '3.2.1-p31', 'jruby-9.4.5.0',
    'ree-1.8.7-2012.02', 'ruby-3.3.0@rails',
])
def test_rvm_console_prompts(version):
    prompt = f'{version} :001 > '
    source = prompt + 'puts "hello"\nhello\n => nil\n'
    tokens = list(RubyConsoleLexer().get_tokens(source))
    assert (Generic.Prompt, prompt) in tokens
    assert (Name.Builtin, 'puts') in tokens
    assert (Generic.Output, 'hello\n') in tokens
    assert (Generic.Output, ' => nil\n') in tokens
    assert ''.join(value for _, value in tokens) == source
    assert not any(token is Error for token, _ in tokens)


@pytest.mark.parametrize('continuation', [' ', '"', "'", '?'])
def test_rvm_continuation_prompts(continuation):
    first = '3.3.0 :001 > '
    second = f'3.3.0 :002{continuation}> '
    source = first + '1 +\n' + second + '2\n => 3\n'
    tokens = list(RubyConsoleLexer().get_tokens(source))
    assert [value for token, value in tokens if token is Generic.Prompt] == [first, second]
    assert ''.join(value for _, value in tokens) == source
    assert (Number.Integer, '2') in tokens


@pytest.mark.parametrize('line', [
    'ruby-3.3.0 release notes\n', '3.3.0 :001 >missing space\n',
    'version :001 > puts 1\n', 'prefix 3.3.0 :001 > puts 1\n',
    '3.3.0 :abc > puts 1\n', '3.3.0 :001 : puts 1\n',
])
def test_rvm_prompt_like_output_stays_output(line):
    assert list(RubyConsoleLexer().get_tokens(line)) == [(Generic.Output, line)]


def test_rvm_multiline_string_prompt():
    source = 'ruby-1.9.2-p180 :001 > "hello\n' + 'ruby-1.9.2-p180 :002"> world"\n'
    tokens = list(RubyConsoleLexer().get_tokens(source))
    assert len([token for token, _ in tokens if token is Generic.Prompt]) == 2
    assert any(token in String and 'world' in value for token, value in tokens)
    assert ''.join(value for _, value in tokens) == source
    assert not any(token is Error for token, _ in tokens)
