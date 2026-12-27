"""
    pygments.lexers.webassembly
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~

    Lexers for the WebAssembly text format.

    The grammar can be found at https://github.com/WebAssembly/spec/blob/master/interpreter/README.md
    and https://webassembly.github.io/spec/core/text/.


    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, words, bygroups
from pygments.token import Text, Comment, Operator, Keyword, String, Number, Punctuation, Name

__all__ = ['WatLexer']

# Instructions without a dot in their name.  All others have one, as in
# ``i32.add``, and no other word has.
builtins = (
    'unreachable', 'nop', 'br', 'br_if', 'br_table', 'br_on_null',
    'br_on_non_null', 'br_on_cast', 'br_on_cast_fail', 'return', 'call',
    'call_indirect', 'call_ref', 'return_call', 'return_call_indirect',
    'return_call_ref', 'drop', 'select', 'throw', 'throw_ref',
    # the first version of exception handling
    'rethrow', 'delegate',
)

types = (
    'i8', 'i16', 'i32', 'i64', 'f32', 'f64', 'v128',
    'i8x16', 'i16x8', 'i32x4', 'i64x2', 'f32x4', 'f64x2',
    'anyref', 'eqref', 'i31ref', 'structref', 'arrayref', 'nullref',
    'funcref', 'nullfuncref', 'exnref', 'nullexnref', 'externref',
    'nullexternref',
)


class WatLexer(RegexLexer):
    """Lexer for the WebAssembly text format.
    """

    name = 'WebAssembly'
    url = 'https://webassembly.org/'
    aliases = ['wast', 'wat']
    filenames = ['*.wat', '*.wast']
    version_added = '2.9'

    # yes, all of these are valid in identifiers
    _idchar = r'[A-Za-z0-9!#$%&\'*+./:<=>?@\\^_`|~-]'
    _num = r'\d(?:_?\d)*'
    _hexnum = r'[\dA-Fa-f](?:_?[\dA-Fa-f])*'

    tokens = {
        'root': [
            (rf'(offset|align)(=)(0x{_hexnum})', bygroups(Keyword, Operator, Number.Hex)),
            (rf'(offset|align)(=)({_num})', bygroups(Keyword, Operator, Number.Integer)),
            (rf'[+-]?(inf|nan(:(0x{_hexnum}|canonical|arithmetic))?)(?!{_idchar})', Number.Float),
            (words(types, suffix=rf'(?!{_idchar})'), Keyword.Type),
            (words(builtins, suffix=rf'(?!{_idchar})'), Name.Builtin),
            (r'[a-z][a-z0-9_-]*(\.[a-z0-9_-]+)+', Name.Builtin),
            # every other word is a keyword
            (rf'[a-z]{_idchar}*', Keyword),
            (rf'\${_idchar}+', Name.Variable),
            # an identifier or the name of an annotation can also be a string
            (r'\$(?=")', Name.Variable),
            (rf'(\()(@{_idchar}*)', bygroups(Punctuation, Name.Decorator)),
            (r';;[^\n]*$', Comment.Single),
            (r'\(;', Comment.Multiline, 'nesting_comment'),
            # a hex float needs a fraction or an exponent, else it is a Hex integer
            (rf'[+-]?0x{_hexnum}(\.({_hexnum})?([pP][+-]?{_num})?|[pP][+-]?{_num})', Number.Float),
            (rf'[+-]?{_num}(\.({_num})?([eE][+-]?{_num})?|[eE][+-]?{_num})', Number.Float),
            (rf'[+-]?0x{_hexnum}', Number.Hex),
            (rf'[+-]?{_num}', Number.Integer),
            (r'[\(\)]', Punctuation),
            (r'"', String.Double, 'string'),
            (r'\s+', Text),
        ],
        'nesting_comment': [
            (r'\(;', Comment.Multiline, '#push'),
            (r';\)', Comment.Multiline, '#pop'),
            (r'[^;(]+', Comment.Multiline),
            (r'[;(]', Comment.Multiline),
        ],
        'string': [
            (r'\\[\dA-Fa-f][\dA-Fa-f]', String.Escape), # must have exactly two hex digits
            (r'\\t', String.Escape),
            (r'\\n', String.Escape),
            (r'\\r', String.Escape),
            (r'\\"', String.Escape),
            (r"\\'", String.Escape),
            (r'\\u\{[\dA-Fa-f](_?[\dA-Fa-f])*\}', String.Escape),
            (r'\\\\', String.Escape),
            (r'"', String.Double, '#pop'),
            (r'[^"\\]+', String.Double),
        ],
    }
