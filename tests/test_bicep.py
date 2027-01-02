"""
    Tests for the Bicep lexer
    ~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexers import get_lexer_by_name, get_lexer_for_filename
from pygments.lexers.bicep import BicepLexer
from pygments.token import Comment, Error, Keyword, Name, Number, Operator, \
    Punctuation, String


def tokens(text):
    return list(BicepLexer().get_tokens(text))


def test_filenames_and_aliases():
    for filename in ('main.bicep', 'main.prod.bicepparam'):
        assert isinstance(get_lexer_for_filename(filename), BicepLexer)
    for alias in ('bicep', 'bicepparam'):
        assert isinstance(get_lexer_by_name(alias), BicepLexer)


def test_directives():
    text = (
        '#disable-next-line BCP035\n'
        '#disable-diagnostics no-unused-vars\n'
        '  #restore-diagnostics\n'
        '#disable-next-line BCP035 // reason\n'
    )
    result = tokens(text)
    assert (Comment.Preproc, '#disable-next-line BCP035') in result
    assert (Comment.Preproc, '#disable-diagnostics no-unused-vars') in result
    assert (Comment.Preproc, '#restore-diagnostics') in result
    assert (Comment.Single, '// reason') in result
    assert (Comment.Preproc, '#disable-next-line BCP035 // reason') not in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text

    # A directive-looking sequence after code on the same line is not a pragma.
    inline = tokens("var x = 1 #restore-diagnostics\n")
    assert not any(token is Comment.Preproc for token, _ in inline)


def test_extension_and_any_type():
    text = (
        "@sys.batchSize(2)\n"
        "extension kubernetes with {\n"
        "  namespace: 'default'\n"
        "}\n"
        "extensionConfig kubernetes {\n"
        "  namespace: 'default'\n"
        "}\n"
        "test canDeploy 'test.bicep' = {\n"
        "  params: {}\n"
        "}\n"
        "param value any\n"
    )
    result = tokens(text)
    assert (Name.Decorator, '@sys.batchSize') in result
    assert (Keyword, 'extension') in result
    assert (Keyword, 'extensionConfig') in result
    assert (Keyword, 'test') in result
    assert (Keyword.Type, 'any') in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_operators():
    text = (
        "type color = 'Red' | 'Blue'\n"
        "var value = obj.?prop[^1]\n"
        "var item = items[?0]\n"
    )
    result = tokens(text)
    assert (Operator, '|') in result
    assert (Operator, '.?') in result
    assert (Operator, '^') in result
    assert (Operator, '?') in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_plain_multiline_string_is_literal():
    text = "var raw = '''literal ${not} // comment'''\n"
    result = tokens(text)
    assert (String, 'literal ') in result
    assert (String, '${') in result
    assert not any(token in Comment for token, _ in result)
    assert all(token is not String.Interpol for token, _ in result)
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_interpolated_multiline_strings():
    one = tokens("var x = $'''a ${length('b')} $${c}'''\n")
    # The extra '$' is literal; the last one still opens interpolation.
    assert [value for token, value in one
            if token is String.Interpol] == ['${', '}', '${', '}']
    assert (String, '$') in one
    assert all(token is not Error for token, _ in one)

    two = tokens("var x = $$'''a ${literal} $${length('b')} $$${c}'''\n")
    assert (String, '${') in two
    assert [value for token, value in two
            if token is String.Interpol] == ['$${', '}', '$${', '}']
    assert (String, '$') in two
    assert all(token is not Error for token, _ in two)

    three = tokens("var x = $$$'''a $${literal} $$${length('b')} $$$${c}'''\n")
    assert (String, '$${') in three
    assert [value for token, value in three
            if token is String.Interpol] == ['$$${', '}', '$$${', '}']
    assert (String, '$') in three
    assert all(token is not Error for token, _ in three)


def test_multiline_string_closing_quotes():
    text = "var x = '''abc''''\n"
    result = tokens(text)
    assert (String, "''''") in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_nested_interpolation():
    text = "var x = $'''value: ${ {a: 'b'}.?a }'''\n"
    result = tokens(text)
    assert (String.Interpol, '${') in result
    assert (String.Interpol, '}') in result
    assert (Punctuation, '{') in result
    assert (Punctuation, '}') in result
    assert (Operator, '.?') in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_comments_escapes_and_literals():
    text = (
        "// line comment with 'quote'\n"
        "/* block\n   comment with // marker */\n"
        "var escaped = 'it\\'s \\u{1F600} \\$'\n"
        "var escaped_hole = 'before \\${not} after'\n"
        "var values = [1, true, false, null]\n"
    )
    result = tokens(text)
    assert (Comment.Single, "// line comment with 'quote'") in result
    assert (Comment.Multiline, '/*') in result
    assert (Comment.Multiline, ' block\n   comment with // marker ') in result
    assert (Comment.Multiline, '*/') in result
    assert (String.Escape, "\\'") in result
    assert (String.Escape, '\\u{1F600}') in result
    assert (String.Escape, '\\$') in result
    assert (String.Escape, '\\${') in result
    assert not any(token is String.Interpol for token, _ in result)
    assert (Number.Integer, '1') in result
    assert (Keyword.Constant, 'true') in result
    assert (Keyword.Constant, 'false') in result
    assert (Keyword.Constant, 'null') in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_unterminated_interpolation_ends_with_line():
    text = "var x = '${foo\nvar y = 1\n'\n"
    result = tokens(text)
    assert (String.Interpol, '${') in result
    assert (Name, 'foo') in result
    assert (Name, 'y') in result
    assert sum(1 for token, value in result
               if token is Keyword and value == 'var') == 2
    assert ''.join(value for _, value in result) == text


def test_resource_derived_types_and_none():
    text = (
        "using none\n"
        "param storage resourceInput<'Microsoft.Storage/storageAccounts@2025-01-01'>\n"
        "output storage2 resourceOutput<'Microsoft.Storage/storageAccounts@2025-01-01'> = storage\n"
    )
    result = tokens(text)
    assert (Keyword.Constant, 'none') in result
    assert (Keyword.Type, 'resourceInput') in result
    assert (Keyword.Type, 'resourceOutput') in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_contextual_keywords_as_keys_and_members():
    text = (
        "type Config = {\n"
        "  type: 'foo'\n"
        "  resource: int\n"
        "}\n"
        "var value = config.type\n"
        "var safe = config.?type\n"
        "var scoped = parent::resource\n"
        "var none = 1\n"
    )
    result = tokens(text)
    assert (Keyword, 'type') in result
    assert (Name, 'type') in result
    assert (Name, 'resource') in result
    assert (Keyword, 'resource') not in result
    assert (Name, 'none') in result
    assert (Keyword.Constant, 'none') not in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text


def test_bicepparam():
    text = (
        "using './main.bicep'\n"
        "extends './base.bicepparam'\n"
        "param location = readEnvironmentVariable('LOCATION', 'eastus')\n"
    )
    result = tokens(text)
    assert (Keyword, 'using') in result
    assert (Keyword, 'extends') in result
    assert (Name.Function, 'readEnvironmentVariable') in result
    assert all(token is not Error for token, _ in result)
    assert ''.join(value for _, value in result) == text
