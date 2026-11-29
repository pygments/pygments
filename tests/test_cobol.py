"""Regression tests for COBOL words beginning with digits."""

import pytest

from pygments.lexers.business import CobolFreeformatLexer, CobolLexer
from pygments.token import Name, Number


@pytest.mark.parametrize('lexer_class', [CobolLexer, CobolFreeformatLexer])
@pytest.mark.parametrize('name', [
    '800-CURRENT-DATE', '800-WHEN-COMPILED', '800-WIN-USERNAME',
    '800-compiled-date-yyyy', '1A', '12ABC34', '99_DATA', '123-A-456', '12E3',
])
@pytest.mark.parametrize('template', ['01 {name} PIC X(24).\n', 'MOVE {name} TO TARGET.\n'])
def test_digit_leading_identifier(lexer_class, name, template):
    text = '       ' + template.format(name=name)
    tokens = list(lexer_class().get_tokens_unprocessed(text))
    assert (text.index(name), Name.Variable, name) in tokens
    assert ''.join(value for _, _, value in tokens) == text
    for offset, _, value in tokens:
        assert text[offset:offset + len(value)] == value


@pytest.mark.parametrize('lexer_class', [CobolLexer, CobolFreeformatLexer])
@pytest.mark.parametrize('literal', ['0', '01', '800', '123456', '99'])
def test_integer_literals_remain_numbers(lexer_class, literal):
    text = '       MOVE ' + literal + ' TO TARGET.\n'
    tokens = list(lexer_class().get_tokens_unprocessed(text))
    assert any(token is Number.Integer and value.strip() == literal
               for _, token, value in tokens)
    assert ''.join(value for _, _, value in tokens) == text


@pytest.mark.parametrize('lexer_class', [CobolLexer, CobolFreeformatLexer])
@pytest.mark.parametrize('literal', ['1.25E-2', '12.5', '-1.25', '+1.25'])
def test_numeric_fragments_are_not_identifiers(lexer_class, literal):
    text = '       MOVE ' + literal + ' TO TARGET.\n'
    tokens = list(lexer_class().get_tokens_unprocessed(text))
    start = text.index(literal)
    # Keep the existing numeric-token behavior out of this identifier fix.
    variables = [value for offset, token, value in tokens
                 if start <= offset < start + len(literal) and token is Name.Variable]
    assert variables == (['E-2'] if literal == '1.25E-2' else [])
