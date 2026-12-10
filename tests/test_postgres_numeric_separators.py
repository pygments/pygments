import pytest

from pygments import lex
from pygments.lexers.sql import PlPgsqlLexer, PostgresLexer
from pygments.token import Number


SEPARATED = [
    "1_000", "12_34_56", "0_0", "1_000.25", "1.2_5", "1_2.3_4",
    "1_000.", ".0_25", "1_2e3", "1e1_0", "1_2.3_4e+1_0", "1_2E-0_1",
]
PLAIN = [
    "0", "123", "1.25", ".25", "12.", "1e2", "1E+2", "1e-2",
    "1.2e3", "0012", "1.e2", ".25e2",
]
INVALID = ["1__0", "1_", "1_.0", "1._0", "1e_2", "1e2_"]


@pytest.mark.parametrize("lexer_type", [PostgresLexer, PlPgsqlLexer])
@pytest.mark.parametrize("literal", SEPARATED)
def test_decimal_separators_stay_inside_one_numeric_token(lexer_type, literal):
    tokens = list(lexer_type().get_tokens_unprocessed(literal))
    assert len(tokens) == 1
    index, token, value = tokens[0]
    assert index == 0
    assert token in Number
    assert value == literal


@pytest.mark.parametrize("lexer_type", [PostgresLexer, PlPgsqlLexer])
@pytest.mark.parametrize("literal", PLAIN)
def test_plain_decimal_literal_is_unchanged(lexer_type, literal):
    tokens = list(lexer_type().get_tokens_unprocessed(literal))
    assert len(tokens) == 1
    assert tokens[0][0] == 0
    assert tokens[0][1] in Number
    assert tokens[0][2] == literal


@pytest.mark.parametrize("lexer_type", [PostgresLexer, PlPgsqlLexer])
@pytest.mark.parametrize("literal", INVALID)
def test_invalid_separator_placement_is_not_one_number(lexer_type, literal):
    tokens = list(lexer_type().get_tokens_unprocessed(literal))
    assert ''.join(value for _, _, value in tokens) == literal
    assert len(tokens) != 1 or tokens[0][1] not in Number


@pytest.mark.parametrize("lexer_type,code", [
    (PostgresLexer, "SELECT 1_000;"),
    (PlPgsqlLexer, "PERFORM 1_000;"),
])
def test_decimal_separators_in_public_lexing(lexer_type, code):
    tokens = list(lex(code, lexer_type(ensurenl=False)))
    assert ''.join(value for _, value in tokens) == code
    assert [value for token, value in tokens if token in Number] == ["1_000"]
