from pygments.lexers import CppLexer
from pygments.token import Keyword, Name


def _significant_tokens(code):
    return [(ttype, value) for ttype, value in CppLexer().get_tokens(code)
            if value.strip()]


def test_auto_return_type_function_name_is_function():
    tokens = _significant_tokens("auto value() { return 1; }\n")
    assert tokens[0] == (Keyword, 'auto')
    assert tokens[1] == (Name.Function, 'value')


def test_auto_variable_declaration_is_unchanged():
    tokens = _significant_tokens("auto x = 1;\n")
    assert tokens[0] == (Keyword, 'auto')
    assert tokens[1] == (Name, 'x')
