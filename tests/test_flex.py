"""Tests for Flex scanner specifications."""

import pytest

from pygments import lex
from pygments.lexers import get_lexer_by_name, get_lexer_for_filename
from pygments.lexers.c_like import FlexLexer
from pygments.token import Comment, Error, Keyword, Name, Number, Operator, String


def tokens(source):
    return list(lex(source, FlexLexer()))


def test_registration():
    assert isinstance(get_lexer_by_name('flex'), FlexLexer)
    assert isinstance(get_lexer_for_filename('scanner.lex'), FlexLexer)
    assert isinstance(get_lexer_for_filename('scanner.l'), FlexLexer)


def test_sections_directives_and_definitions():
    source = ('%option noyywrap prefix="scan"\n%s ACTIVE\n%x STR\n'
              '%{\n#include <stdio.h>\n%}\n'
              'DIGIT [[:digit:]]\n%%\n{DIGIT}{2,4} return 1;\n'
              '%%\nint main(void) { return 0; }\n')
    result = tokens(source)
    assert ''.join(value for _, value in result) == source
    assert not [value for token, value in result if token in Error]
    assert (Keyword, '%option') in result
    assert (Name.Attribute, 'noyywrap') in result
    assert (Name.Constant, 'DIGIT') in result
    assert (Name.Constant, '{DIGIT}') in result
    assert (Number, '{2,4}') in result
    assert (Keyword.Type, 'int') in result


def test_start_conditions_and_nested_c_actions():
    source = ('%x STR\n%%\n<STR>{\n'
              '"end" { if (x) { puts("}"); /* } */ } }\n'
              '}\n<STR><<EOF>> return 0;\n'
              'next return 2;\n%%\nint end;\n')
    result = tokens(source)
    assert not [value for token, value in result if token in Error]
    assert (Name.Label, '<STR>') in result
    assert (Keyword, '<<EOF>>') in result
    assert (String.Double, '}') in result
    assert (Comment.Multiline, ' } ') in result
    assert (String.Regex, 'next') in result
    assert (Keyword.Type, 'int') in result


def test_escaped_whitespace_and_character_classes():
    source = '%%\nfoo\\ bar[[:digit:]][^]]+ return 1;\n'
    result = tokens(source)
    assert (String.Escape, '\\ ') in result
    assert (String.Regex, '[:digit:]') in result
    assert (String.Regex, '[^]') in result
    assert (Keyword, 'return') in result
    assert not [value for token, value in result if token in Error]


def test_extended_patterns_and_pattern_comments():
    source = ('%%\n(?x: a /* comment */ (b c)\n d) return 1;\n'
              'a(?# comment\ncontinued)b return 2;\n')
    result = tokens(source)
    assert (Operator, '(?x:') in result
    assert (Comment.Multiline, ' comment ') in result
    assert (Comment.Multiline, ' comment\ncontinued') in result
    assert sum(token is Keyword and value == 'return' for token, value in result) == 2
    assert not [value for token, value in result if token in Error]


def test_code_blocks_in_both_sections_and_top():
    source = ('%top{\n#include <stdio.h>\n}\n%%\n'
              '%{\nint local = 1;\n%}\nfoo return local;\n')
    result = tokens(source)
    assert (Keyword, '%top') in result
    assert (Name, 'local') in result
    assert (String.Regex, 'foo') in result
    assert not [value for token, value in result if token in Error]


def test_unbraced_action_with_multiline_comment():
    source = '%%\nfoo /* comment\ncontinued */\nbar return 1;\n'
    result = tokens(source)
    assert (Comment.Multiline, ' comment\ncontinued ') in result
    assert (String.Regex, 'bar') in result
    assert (Keyword, 'return') in result


@pytest.mark.parametrize('source', [
    '%%\n' + '\\a' * 40 + '!',
    '%{\n' + 'a' * 5000,
    '%%\n[' + 'a' * 5000,
    '%%\n"' + 'a' * 5000,
    '%%\nfoo {' + 'a' * 5000,
])
def test_incomplete_input_is_preserved(source):
    assert ''.join(value for _, value in tokens(source)).rstrip('\n') == source
