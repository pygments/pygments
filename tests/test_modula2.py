from pygments.lexers.modula2 import Modula2Lexer


def test_xds_pseudo_builtins_are_separate_entries():
    builtins = Modula2Lexer.xds_additional_pseudo_builtins
    assert 'void' in builtins
    assert 'COMPILER' in builtins
    assert 'voidCOMPILER' not in builtins
