"""
    pygments.lexers.devicetree
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

    Lexers for Devicetree language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, include, default, words
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Text, Whitespace

__all__ = ['DevicetreeLexer']


class DevicetreeLexer(RegexLexer):
    """
    Lexer for Devicetree files.
    """

    name = 'Devicetree'
    url = 'https://www.devicetree.org/'
    aliases = ['devicetree', 'dts']
    filenames = ['*.dts', '*.dtsi']
    mimetypes = ['text/x-c']
    version_added = '2.7'

    #: optional Whitespace or /*...*/ style comment
    _ws = r'\s*(?:/[*][^*/]*?[*]/\s*)*'

    tokens = {
        'macro': [
            # Include preprocessor directives (C style):
            (r'(#include)(' + _ws + r')([^\n]+)',
             bygroups(Comment.Preproc, Comment.Multiline, Comment.PreprocFile)),
            # Define preprocessor directives (C style):
            (r'(#define)(' + _ws + r')([^\n]+)',
             bygroups(Comment.Preproc, Comment.Multiline, Comment.Preproc)),
            # devicetree style with file:
            (r'(/[^*/{]+/)(' + _ws + r')("[^\n{]+")',
             bygroups(Comment.Preproc, Comment.Multiline, Comment.PreprocFile)),
            # devicetree style with property:
            (r'(/[^*/{]+/)(' + _ws + r')([^\n;{]*)([;]?)',
             bygroups(Comment.Preproc, Comment.Multiline, Comment.Preproc, Punctuation)),
        ],
        'whitespace': [
            (r'\n', Whitespace),
            (r'\s+', Whitespace),
            (r'\\\n', Text),  # line continuation
            (r'//(\n|[\w\W]*?[^\\]\n)', Comment.Single),
            (r'/(\\\n)?[*][\w\W]*?[*](\\\n)?/', Comment.Multiline),
            # Open until EOF, so no ending delimiter
            (r'/(\\\n)?[*][\w\W]*', Comment.Multiline),
        ],
        'statements': [
            (r'(L?)(")', bygroups(String.Affix, String), 'string'),
            (r'0x[0-9a-fA-F]+', Number.Hex),
            (r'\d+', Number.Integer),
            # the label is bounded, since the rule is tried again from each
            # position of a long word
            (r'([^\s{}/*]{0,100})(\s*)(:)', bygroups(Name.Label, Text, Punctuation), '#pop'),
            (words(('compatible', 'model', 'phandle', 'status', '#address-cells',
                    '#size-cells', 'reg', 'virtual-reg', 'ranges', 'dma-ranges',
                    'device_type', 'name'), suffix=r'\b'), Keyword.Reserved),
            (r'[~!%^&*+=|?:<>/#-]', Operator),
            (r'[(){},.\]]', Punctuation),
            (r'\[', Punctuation, 'bytestring'),
            # the list is bounded, since the lookahead is repeated for each
            # name of a long list
            # and so is the length of the names
            (r'[a-zA-Z_][\w-]{0,99}'
             r'(?=(?:\s*,' + _ws + r'[a-zA-Z_][\w-]{0,99}){0,32}' + _ws + r'[=;])',
             Name),
            (r'[a-zA-Z_]\w*', Name.Attribute),
        ],
        'root': [
            include('whitespace'),
            include('macro'),
            # Overlay/fragment: &label { ... } or &{/path/to/node} { ... }
            (r'(&)(?:([A-Za-z_]\w*)|(\{)([^}]+)(\}))(' + _ws + r')(\{)',
             bygroups(Operator, Name.Label, Punctuation, Name.Entity,
                      Punctuation, Comment.Multiline, Punctuation), 'node'),
            # Nodes
            (r'([^/*@\s&]{1,100}|/)(?:(@)((?:0x)?[0-9a-fA-F,]*))?(' + _ws + r')(\{)',
             bygroups(Name.Tag, Operator, Number.Integer,
                      Comment.Multiline, Punctuation), 'node'),

            default('statement'),
        ],
        'statement': [
            include('whitespace'),
            include('statements'),
            (';', Punctuation, '#pop'),
        ],
        'node': [
            include('whitespace'),
            include('macro'),
            # Overlay/fragment: &label { ... } or &{/path/to/node} { ... }
            (r'(&)(?:([A-Za-z_]\w*)|(\{)([^}]+)(\}))(' + _ws + r')(\{)',
             bygroups(Operator, Name.Label, Punctuation, Name.Entity,
                      Punctuation, Comment.Multiline, Punctuation), '#push'),
            (r'([^/*@\s&]{1,100}|/)(?:(@)((?:0x)?[0-9a-fA-F,]*))?(' + _ws + r')(\{)',
             bygroups(Name.Tag, Operator, Number.Integer,
                      Comment.Multiline, Punctuation), '#push'),

            include('statements'),

            (r'\};', Punctuation, '#pop'),
            (';', Punctuation),
        ],
        'string': [
            (r'"', String, '#pop'),
            (r'\\([\\abfnrtv"\']|x[a-fA-F0-9]{2,4}|'
             r'u[a-fA-F0-9]{4}|U[a-fA-F0-9]{8}|[0-7]{1,3})', String.Escape),
            (r'[^\\"\n]+', String),  # all other characters
            (r'\\\n', String),  # line continuation
            (r'\\', String),  # stray backslash
        ],
        'bytestring': [
            include('whitespace'),
            (r'\]', Punctuation, '#pop'),
            # a word of hex pairs is one token, so that a long one is not
            # scanned again for every pair
            (r'(?:[0-9a-fA-F]{2})+\b', Number.Hex),
            # C preprocessor macros, e.g. [FOO_BYTE 01]
            (r'[a-zA-Z_]\w*', Name.Attribute),
        ],
    }
