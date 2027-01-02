"""Tests for function definitions and calls."""

from pygments import lex, format
from pygments.formatters import HtmlFormatter
from pygments.lexers import get_lexer_by_name
from pygments.styles import get_style_by_name
from pygments.style import Style
from pygments.token import Keyword, Name, Operator, Punctuation
import pytest


def test_lua_definitions_and_calls():
    source = 'function obj.method(x) return obj.other(x) end\nobj.method(1)\n'
    names = [(token, value) for token, value in lex(source, get_lexer_by_name('lua'))
             if value in ('method', 'other')]
    assert names == [(Name.Function, 'method'), (Name.Function.Call, 'other'),
                     (Name.Function.Call, 'method')]


def test_css_function_calls_and_html_class():
    tokens = list(lex('a { width: outer(inner(1px)); }', get_lexer_by_name('css')))
    assert [(token, value) for token, value in tokens if value in ('outer', 'inner')] == [
        (Name.Function.Call, 'outer'), (Name.Function.Call, 'inner')]
    assert '<span class="fc">outer</span>' in format(tokens, HtmlFormatter())


def test_styles_can_distinguish_calls():
    default = get_style_by_name('default')
    assert default.token_style(Name.Function.Call).color == default.token_style(Name.Variable).color
    one_dark = get_style_by_name('one-dark')
    assert one_dark.token_style(Name.Function).bold
    assert not one_dark.token_style(Name.Function.Call).bold
    assert one_dark.token_style(Name.Function.Call).color == one_dark.token_style(Name.Function).color
    class CustomStyle(Style):
        styles = {Name.Function: '#123456'}

    assert CustomStyle.token_style(Name.Function.Call) == CustomStyle.token_style(Name.Function)


def test_template_component_definitions_and_calls():
    for language in ('mason', 'myghty'):
        tokens = lex('<%def foo>hi</%def> <& /foo &>', get_lexer_by_name(language))
        assert [(t, v.strip()) for t, v in tokens if t in Name.Function] == [
            (Name.Function, 'foo'), (Name.Function.Call, '/foo')]


def test_call_only_rules():
    for language, source, name in [('moocode', 'foo(1)', 'foo'),
                                    ('luau', 'obj.foo(1)', 'foo')]:
        assert (Name.Function.Call, name) in list(lex(source, get_lexer_by_name(language)))


def test_reference_styles_and_html():
    style = get_style_by_name('default')
    for parent in (Name.Class, Name.Namespace):
        assert style.token_style(parent).bold
        assert not style.token_style(parent.Ref).bold
    html = format([(Name.Class.Ref, 'C'), (Name.Namespace.Ref, 'pkg')], HtmlFormatter())
    assert '<span class="ncr">C</span>' in html
    assert '<span class="nnr">pkg</span>' in html

    class CustomStyle(Style):
        styles = {Name.Class: '#123456', Name.Namespace: '#654321'}

    for parent in (Name.Class, Name.Namespace):
        assert CustomStyle.token_style(parent.Ref) == CustomStyle.token_style(parent)


@pytest.mark.parametrize(('language', 'source', 'name'), [
    ('jmespath', 'length(foo)', 'length'),
    ('numbair', 'call(x)', 'call'),
    ('mupad', 'foo(x)', 'foo'),
    ('pig', 'foo(x)', 'foo'),
    ('scss', 'a { width: foo(2); }', 'foo'),
    ('less', 'a { width: foo(2); }', 'foo'),
    ('blueprint', 'Button { label: handler(); }', 'handler'),
])
def test_call_tokens_in_other_lexers(language, source, name):
    assert (Name.Function.Call, name) in list(lex(source, get_lexer_by_name(language)))


def test_blueprint_object_type_is_reference():
    tokens = list(lex('Button { label: handler(); }', get_lexer_by_name('blueprint')))
    assert (Name.Class.Ref, 'Button') in tokens


def test_python_imports_keep_namespace_token():
    tokens = list(lex('import xyz\nfrom xyz import value\n', get_lexer_by_name('python')))
    assert [(t, v) for t, v in tokens if v == 'xyz'] == [
        (Name.Namespace, 'xyz'), (Name.Namespace, 'xyz')]


def test_erlang_qualified_call_and_definition():
    tokens = list(lex('foo(X) -> mod:bar(X).\n', get_lexer_by_name('erlang')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Namespace.Ref, 'mod') in tokens
    assert (Name.Function.Call, 'bar') in tokens


@pytest.mark.parametrize('language', ['django', 'twig'])
def test_template_filter_call(language):
    tokens = list(lex('{{ value|lower }}', get_lexer_by_name(language)))
    assert (Name.Function.Call, 'lower') in tokens


@pytest.mark.parametrize(('language', 'source'), [
    ('berry', 'def foo()\n foo()\n end\n'),
    ('jsonnet', 'local foo(x) = x; foo(1)'),
    ('tact', 'fun foo() { foo(); }'),
    ('abap', 'FORM foo. PERFORM foo.'),
    ('golo', 'function foo = |x| -> foo(x)'),
])
def test_definition_and_call_in_other_lexers(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens


def test_golo_import_and_qualifier():
    tokens = list(lex('import example.path\nexample::foo()\n', get_lexer_by_name('golo')))
    assert (Name.Namespace, 'example.path') in tokens
    assert (Name.Namespace.Ref, 'example') in tokens


def test_tact_struct_initialization_is_reference():
    tokens = list(lex('fun foo() { let x = Thing{}; }', get_lexer_by_name('tact')))
    assert (Name.Class.Ref, 'Thing') in tokens


@pytest.mark.parametrize(('language', 'source'), [
    ('forth', ': foo bar ; foo'),
    ('bbcbasic', '10 DEF FNfoo(x)\n20 A=FNfoo(1)\n'),
    ('praat', 'procedure foo: x\nendproc\n@foo: 1\n'),
])
def test_more_definition_and_call_pairs(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens


@pytest.mark.parametrize(('language', 'source', 'name'), [
    ('r', 'foo(1)', 'foo'),
    ('smalltalk', 'foo\n  self bar.\n', 'bar'),
    ('liquid', '{{ value | downcase }}', 'downcase'),
    ('robotframework', '*** Test Cases ***\nExample\n    Log    hello\n', 'Log'),
])
def test_more_call_only_rules(language, source, name):
    assert (Name.Function.Call, name) in list(lex(source, get_lexer_by_name(language)))


def test_rust_imports_and_qualified_type_references():
    source = ('use foo::{bar, Thing, nested::baz as alias};\nstruct Thing {}\n'
              'fn f(x: alpha::Thing) -> Thing { alpha::beta::go(); }\n')
    tokens = list(lex(source, get_lexer_by_name('rust')))
    assert (Name.Namespace, 'foo') in tokens
    assert (Name.Function.Call, 'bar') in tokens
    assert (Name.Namespace, 'nested') in tokens
    assert (Name.Function.Call, 'baz') in tokens
    assert (Name, 'alias') in tokens
    assert (Name.Class, 'Thing') in tokens
    assert (Name.Class.Ref, 'Thing') in tokens
    assert (Name.Namespace.Ref, 'alpha') in tokens
    assert (Name.Namespace.Ref, 'beta') in tokens


def test_rust_imported_names_and_aliases():
    tokens = list(lex('use abc::{def, Widget, Ωmega, ghi as local};',
                      get_lexer_by_name('rust')))
    assert (Name.Namespace, 'abc') in tokens
    assert (Name.Function.Call, 'def') in tokens
    assert (Name.Function.Call, 'ghi') in tokens
    assert (Name.Class.Ref, 'Widget') in tokens
    assert (Name.Class.Ref, 'Ωmega') in tokens
    assert (Name, 'local') in tokens


def test_typst_function_definition_and_call():
    tokens = list(lex('#let foo(x) = x\n#foo(1)\n', get_lexer_by_name('typst')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, '#foo') in tokens


def test_jslt_function_definition_and_reference():
    tokens = list(lex('def foo(x) $x\nfoo:bar(1)', get_lexer_by_name('jslt')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo:bar') in tokens


def test_savi_function_definition_and_call():
    tokens = list(lex(':fun foo\n  foo()\n', get_lexer_by_name('savi')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens


def test_scheme_nested_function_definitions_and_calls():
    source = '(define (outer x) (define (inner y) (worker y)) (inner x))\n(outer 1)'
    tokens = list(lex(source, get_lexer_by_name('scheme')))
    assert (Name.Function, 'outer') in tokens
    assert (Name.Function, 'inner') in tokens
    assert (Name.Function.Call, 'worker') in tokens
    assert (Name.Function.Call, 'inner') in tokens
    assert (Name.Function.Call, 'outer') in tokens


def test_scheme_variable_definition_and_builtin_calls():
    tokens = list(lex('(define value 1) (display value)', get_lexer_by_name('scheme')))
    assert (Name.Variable, 'value') in tokens
    assert (Name.Builtin, 'display') in tokens


def test_scheme_let_bindings_and_lambda_parameters():
    source = '(let loop ((x (f 1)) (g (lambda (y) y))) (loop x))'
    tokens = list(lex(source, get_lexer_by_name('scheme')))
    assert (Name.Function, 'loop') in tokens
    assert (Name.Function.Call, 'loop') in tokens
    assert (Name.Function.Call, 'f') in tokens
    for name in ('x', 'g', 'y'):
        assert (Name.Variable, name) in tokens
        assert (Name.Function.Call, name) not in tokens


def test_cpp_using_and_qualified_names():
    source = ('using abc::def;\nusing namespace alpha::beta;\n'
              'void f() { abc::def::run(); }\n')
    tokens = list(lex(source, get_lexer_by_name('cpp')))
    assert (Name.Namespace, 'abc') in tokens
    assert (Name.Namespace, 'def') in tokens
    assert (Name.Namespace, 'alpha') in tokens
    assert (Name.Namespace, 'beta') in tokens
    assert (Name.Namespace.Ref, 'abc') in tokens
    assert (Name.Namespace.Ref, 'def') in tokens


def test_smali_definitions_and_references():
    source = ('.class public Lfoo/Example;\n.super Lfoo/Base;\n'
              '.method foo()V\n invoke-static {}, Lfoo/Other;->foo()V\n'
              ' invoke-direct {}, Lfoo/Other;-><init>()V\n.end method')
    tokens = list(lex(source, get_lexer_by_name('smali')))
    assert (Name.Class, 'Example') in tokens
    assert (Name.Class.Ref, 'Base') in tokens
    assert (Name.Class.Ref, 'Other') in tokens
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens
    assert (Name.Function.Call, '<init>') in tokens


@pytest.mark.parametrize(('language', 'source'), [
    ('objective-j', 'function foo() { foo(); }'),
    ('vcl', 'sub foo { call foo; }'),
])
def test_objective_j_and_vcl_definitions_and_calls(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens


def test_objective_j_superclass_reference():
    tokens = list(lex('@interface Child : Parent\n@end', get_lexer_by_name('objective-j')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


def test_graphql_type_definitions_and_references():
    source = 'type Child implements Parent { field: Other }\nunion Result = Child | Other\n'
    tokens = list(lex(source, get_lexer_by_name('graphql')))
    for name in ('Child', 'Result'):
        assert (Name.Class, name) in tokens
    for name in ('Parent', 'Child', 'Other'):
        assert (Name.Class.Ref, name) in tokens


def test_blitzmax_class_definitions_and_references():
    source = 'Type Child Extends Parent\nLocal x:Parent = New Parent\n'
    tokens = list(lex(source, get_lexer_by_name('blitzmax')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


def test_ooc_method_call_and_attribute():
    tokens = list(lex('thing.foo()\nthing.field\n', get_lexer_by_name('ooc')))
    assert (Name.Function.Call, 'foo') in tokens
    assert (Name.Attribute, 'field') in tokens


def test_zeek_function_and_event_definitions_and_calls():
    source = 'function foo(x: count) { bar(x); }\nevent event_name() { foo(1); }\n'
    tokens = list(lex(source, get_lexer_by_name('zeek')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function, 'event_name') in tokens
    assert (Name.Function.Call, 'bar') in tokens
    assert (Name.Function.Call, 'foo') in tokens


@pytest.mark.parametrize(('language', 'source'), [
    ('bare', 'type Child { field: Parent\n}\ntype Alias Parent\n'),
    ('webidl', 'interface Child : Parent { attribute Parent item; };'),
    ('systemverilog', 'class Child extends Parent; endclass : Child'),
])
def test_class_definitions_and_references(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


@pytest.mark.parametrize(('language', 'source'), [
    ('tads3', 'class Child: Parent\n;\n'),
    ('xpp', 'class Child extends Parent {}'),
])
def test_additional_class_inheritance(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


def test_smithy_namespaces_and_shape_references():
    source = 'namespace example\nuse lib#Shape\nstructure Child {}\napply Child @trait\n'
    tokens = [(token, value.strip()) for token, value in
              lex(source, get_lexer_by_name('smithy'))]
    assert (Name.Namespace, 'example') in tokens
    assert (Name.Namespace, 'lib#Shape') in tokens
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Child') in tokens


def test_monkey_type_definitions_and_references():
    source = 'Class Child Extends Parent\nLocal x:Parent = New Parent\n'
    tokens = list(lex(source, get_lexer_by_name('monkey')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


def test_luau_type_definitions_and_references():
    source = 'type Child = Parent\nlocal x: Child = y\nfunction obj.foo() end\n'
    tokens = list(lex(source, get_lexer_by_name('luau')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens
    assert (Name.Variable, 'obj') in tokens
    assert (Name.Function, 'foo') in tokens


def test_sas_macro_call():
    tokens = list(lex('%macro foo(x); %mend; %foo(1);', get_lexer_by_name('sas')))
    assert (Name.Function.Call, '%foo') in tokens
    assert (Name.Builtin, '%macro') in tokens


def test_postscript_executable_name():
    tokens = list(lex('/foo { bar } def foo\n', get_lexer_by_name('postscript')))
    assert (Name.Variable, '/foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens
    assert (Name.Function.Call, 'bar') in tokens


def test_wikitext_magic_variable_and_parser_function():
    tokens = list(lex('{{PAGENAME}} {{#if:x|yes|no}}', get_lexer_by_name('wikitext')))
    assert (Name.Builtin, 'PAGENAME') in tokens
    assert (Name.Function.Call, '#if') in tokens


def test_vyper_event_and_import_references():
    source = ('event Transfer:\n    value: uint256\nlog Transfer(value=1)\n'
              'from vyper.interfaces import ERC20\n')
    tokens = list(lex(source, get_lexer_by_name('vyper')))
    assert (Name.Class, 'Transfer') in tokens
    assert (Name.Class.Ref, 'Transfer') in tokens
    assert (Name.Namespace, 'vyper.interfaces') in tokens
    assert (Name.Class.Ref, 'ERC20') in tokens


def test_fantom_type_and_member_references():
    source = 'class Child : Parent { Void foo() { obj.bar(); obj.field } }'
    tokens = list(lex(source, get_lexer_by_name('fan')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'bar') in tokens
    assert (Name.Attribute, 'field') in tokens


def test_moonbit_implementation_type_references():
    source = 'struct Child {}\nimpl Show for Child\n'
    tokens = list(lex(source, get_lexer_by_name('moonbit')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Show') in tokens
    assert (Name.Class.Ref, 'Child') in tokens


@pytest.mark.parametrize(('language', 'source'), [
    ('bnf', '<term> ::= <factor>\n'),
    ('abnf', 'term = factor\n'),
    ('peg', 'term <- factor\n'),
    ('cddl', 'term = factor\n'),
])
def test_grammar_rule_definitions_and_references(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Class, 'term') in tokens
    assert (Name.Class.Ref, 'factor') in tokens


def test_capnp_type_definitions_and_references():
    tokens = list(lex('struct Person { friends @0 :List(Person); }',
                      get_lexer_by_name('capnp')))
    assert (Name.Class, 'Person') in tokens
    assert (Name.Class.Ref, 'Person') in tokens
    assert (Name.Class.Ref, 'List') in tokens


def test_cddl_generic_rule_definition():
    tokens = list(lex('container<T> = [T]', get_lexer_by_name('cddl')))
    assert (Name.Class, 'container') in tokens
    assert (Name.Class.Ref, 'T') in tokens


@pytest.mark.parametrize(('language', 'source'), [
    ('wren', 'class Child is Parent {}'),
    ('objective-c', '@interface Child : Parent\n@end'),
    ('objective-c++', '@interface Child : Parent\n@end'),
])
def test_wren_and_objective_c_inheritance(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


@pytest.mark.parametrize(('language', 'source', 'name'), [
    ('swift', 'import SomeModule\n', 'SomeModule'),
    ('elm', 'import Other.Module\n', 'Other.Module'),
])
def test_module_imports_use_namespace(language, source, name):
    assert (Name.Namespace, name) in list(lex(source, get_lexer_by_name(language)))


def test_swift_extension_refers_to_existing_type():
    tokens = list(lex('class Child {}\nextension Child {}\n', get_lexer_by_name('swift')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Child') in tokens


def test_mumps_function_calls_and_routine_reference():
    tokens = list(lex('FOO(X) WRITE $LENGTH(X),$$BAR^ROUTINE(X)\n',
                      get_lexer_by_name('mumps')))
    assert (Name.Function, 'FOO') in tokens
    assert (Name.Function.Call, '$LENGTH') in tokens
    assert (Name.Function.Call, 'BAR') in tokens
    assert (Name.Namespace.Ref, 'ROUTINE') in tokens


def test_moonscript_class_definition_and_reference():
    tokens = list(lex('class Child extends Parent\n  foo: => Parent()\n',
                      get_lexer_by_name('moonscript')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


def test_jasmin_definitions_and_references():
    source = ('.class public example/Child\n.super example/Parent\n'
              '.method public foo()V\n invokestatic example/Helper/bar()V\n.end method\n')
    tokens = list(lex(source, get_lexer_by_name('jasmin')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'bar') in tokens


def test_lsl_state_definitions_and_transition():
    source = 'state idle { state_entry() { llSay(0, "x"); state active; } }\nstate active {}'
    tokens = list(lex(source, get_lexer_by_name('lsl')))
    assert (Name.Class, 'idle') in tokens
    assert (Name.Class, 'active') in tokens
    assert (Name.Class.Ref, 'active') in tokens
    assert (Name.Builtin, 'llSay') in tokens


def test_tsql_builtin_types_and_functions():
    tokens = list(lex('DECLARE @x INT; SELECT ABS(@x);', get_lexer_by_name('tsql')))
    assert (Keyword.Type, 'INT') in tokens
    assert (Name.Builtin, 'ABS') in tokens


@pytest.mark.parametrize('language', ['clojure', 'clojurescript', 'hy'])
def test_lisp_defn_and_calls(language):
    tokens = list(lex('(defn foo [x] (bar x)) (foo 1)', get_lexer_by_name(language)))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens
    assert (Name.Function.Call, 'bar') in tokens


@pytest.mark.parametrize('language', ['clojure', 'clojurescript', 'hy'])
def test_quoted_lisp_list_is_not_a_call(language):
    tokens = list(lex("'(foo bar)", get_lexer_by_name(language)))
    assert (Name.Variable, 'foo') in tokens


@pytest.mark.parametrize(('language', 'source', 'name'), [
    ('actionscript', 'parseInt("1")', 'parseInt'),
    ('autohotkey', 'StrLen("x")', 'StrLen'),
    ('autoit', 'Abs(1)', 'Abs'),
    ('apl', '⎕IO', '⎕IO'),
    ('mysql', 'MAX(x)', 'MAX'),
    ('googlesql', 'COUNT(x)', 'COUNT'),
    ('terraform', 'x = length(var.x)', 'length'),
    ('thingsdb', 'x.len()', 'len'),
])
def test_builtin_functions_are_not_definitions(language, source, name):
    assert (Name.Builtin, name) in list(lex(source, get_lexer_by_name(language)))


def test_cfengine_bundle_definition_and_call():
    tokens = list(lex('bundle agent test(x) { foo(); }', get_lexer_by_name('cfengine3')))
    assert (Name.Function, 'test') in tokens
    assert (Name.Function.Call, 'foo') in tokens


@pytest.mark.parametrize('language', ['ambienttalk', 'fancy'])
def test_keyword_message_definition_and_call(language):
    tokens = list(lex('def foo: x bar: y { x }\nobj foo: 1', get_lexer_by_name(language)))
    assert (Name.Function, 'foo:') in tokens
    assert (Name.Function, 'bar:') in tokens
    assert (Name.Function.Call, 'foo:') in tokens


def test_fancy_unary_method_definition():
    tokens = list(lex('def to_s {}\ndef self class_method {}', get_lexer_by_name('fancy')))
    assert (Name.Function, 'to_s') in tokens
    assert (Name.Function, 'class_method') in tokens


def test_bst_function_definition_and_reference():
    tokens = list(lex("FUNCTION {foo} { 'bar }", get_lexer_by_name('bst')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, "'bar") in tokens


def test_mcfunction_calls_and_other_resource_names():
    source = ('function demo:foo\nexecute as @s run function demo:bar\n'
              'loot give @s loot demo:loot\n')
    tokens = list(lex(source, get_lexer_by_name('mcfunction')))
    assert (Name.Function.Call, 'demo:foo') in tokens
    assert (Name.Function.Call, 'demo:bar') in tokens
    assert (Name.Entity, 'demo:loot') in tokens


def test_nit_class_definition_and_type_reference():
    tokens = list(lex('class Child\n var x: Parent\nend', get_lexer_by_name('nit')))
    assert (Name.Class, 'Child') in tokens
    assert (Name.Class.Ref, 'Parent') in tokens


def test_trafficscript_definitions_calls_and_names():
    tokens = list(lex('sub foo() { bar(); value; }', get_lexer_by_name('rts')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'bar') in tokens
    assert (Name, 'value') in tokens


def test_css_class_and_id_selectors():
    tokens = list(lex('.active #target {}', get_lexer_by_name('css')))
    assert (Name.Class.Ref, 'active') in tokens
    assert (Name.Attribute, 'target') in tokens


@pytest.mark.parametrize(('language', 'source', 'class_name', 'id_name'), [
    ('haml', '%div.card#main', '.card', '#main'),
    ('scss', '.card #main {}', 'card', 'main'),
])
def test_markup_selectors(language, source, class_name, id_name):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Class.Ref, class_name) in tokens
    assert (Name.Attribute, id_name) in tokens


@pytest.mark.parametrize('language', ['livescript', 'coffee', 'earl-grey'])
def test_anonymous_function_arrow_is_operator(language):
    tokens = list(lex('(x) -> x', get_lexer_by_name(language)))
    assert (Operator, '->') in tokens


def test_devicetree_nodes_and_overlay_labels():
    tokens = list(lex('/ { serial@0 { }; };\n&uart0 { };',
                      get_lexer_by_name('devicetree')))
    assert (Name.Tag, 'serial') in tokens
    assert (Name.Label, 'uart0') in tokens


def test_tal_labels_and_calls():
    tokens = list(lex('@start !exit ?skip action', get_lexer_by_name('tal')))
    for label in ('@start', '!exit', '?skip'):
        assert (Name.Label, label) in tokens
    assert (Name.Function.Call, 'action') in tokens


def test_make_target_is_a_label():
    assert (Name.Label, 'target') in list(lex('target: dep\n', get_lexer_by_name('make')))


@pytest.mark.parametrize(('language', 'source'), [
    ('smarty', '{function name="foo"}body{/function} {foo}'),
    ('velocity', '#macro(foo $x) x #end #foo(1)'),
])
def test_template_macro_definition_and_call(language, source):
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens


def test_vhdl_design_units_and_labels():
    source = ('library ieee;\nuse ieee.std_logic_1164.all;\n'
              'entity Top is end Top;\narchitecture rtl of Top is\n'
              'begin\nlabel1: process end process label1;\nend rtl;')
    tokens = list(lex(source, get_lexer_by_name('vhdl')))
    assert (Name.Namespace, 'ieee.std_logic_1164.') in tokens
    assert (Name.Class, 'Top') in tokens
    assert (Name.Class.Ref, 'Top') in tokens
    assert (Name.Label, 'label1') in tokens


@pytest.mark.parametrize('language', ['haskell', 'purescript'])
def test_haskell_style_imports_and_lambda(language):
    source = 'import Data.Foo (bar, value)\nf x = \\y -> x\n'
    tokens = list(lex(source, get_lexer_by_name(language)))
    assert (Name.Namespace, 'Data.Foo') in tokens
    assert (Name, 'bar') in tokens
    assert (Name.Function, 'f') in tokens
    assert (Operator, '\\') in tokens


@pytest.mark.parametrize('declaration', [
    'declare function local:foo() { 1 };',
    'declare %private function local:foo() { 1 };',
])
def test_xquery_function_declarations_and_references(declaration):
    tokens = list(lex(declaration + ' local:foo(1), local:foo#1',
                      get_lexer_by_name('xquery')))
    assert (Name.Function, 'local:foo') in tokens
    assert tokens.count((Name.Function.Call, 'local:foo')) == 2


def test_factor_definitions_references_and_stack_effect():
    tokens = list(lex(': foo ( x -- y ) ;\nM: widget foo ( x -- y ) ;\n'
                      'FORGET: foo\nTUPLE: child < parent ;',
                      get_lexer_by_name('factor')))
    assert (Name.Function, 'foo') in tokens
    assert (Name.Function.Call, 'foo') in tokens
    assert (Name.Class.Ref, 'widget') in tokens
    assert (Name.Class, 'child') in tokens
    assert (Name.Class.Ref, 'parent') in tokens
    assert (Punctuation, '--') in tokens
