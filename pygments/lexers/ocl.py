"""
    pygments.lexers.ocl
    ~~~~~~~~~~~~~~~~~~~

    Lexer for the Object Constraint Language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, default, words
from pygments.regexopt import regex_opt
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Whitespace

__all__ = ['OCLLexer']


class OCLLexer(RegexLexer):
    """
    For the Object Constraint Language (OCL) of the OMG.
    """

    name = 'OCL'
    aliases = ['ocl']
    filenames = ['*.ocl']
    url = 'https://www.omg.org/spec/OCL/2.4'
    version_added = '2.22'

    # The reserved words, except the operators and the constants.
    _keywords = (
        'body', 'context', 'def', 'derive', 'else', 'endif', 'endpackage',
        'if', 'in', 'init', 'inv', 'let', 'package', 'post', 'pre', 'static',
        'then',
    )

    # The restricted words that are the names of types.
    _types = (
        'Bag', 'Boolean', 'Collection', 'Integer', 'OclAny', 'OclInvalid',
        'OclMessage', 'OclVoid', 'OrderedSet', 'Real', 'Sequence', 'Set',
        'String', 'Tuple', 'UnlimitedNatural',
    )

    _operators = ('and', 'implies', 'not', 'or', 'xor')

    # The operations of the standard library.
    _operations = (
        # OclAny and OclMessage
        'allInstances', 'hasReturned', 'isOperationCall', 'isSignalSent',
        'oclAsSet', 'oclAsType', 'oclInState', 'oclIsInvalid', 'oclIsKindOf',
        'oclIsNew', 'oclIsTypeOf', 'oclIsUndefined', 'oclLocale', 'oclType',
        # Real and Integer
        'abs', 'div', 'floor', 'max', 'min', 'mod', 'round', 'toString',
        # String
        'at', 'characters', 'concat', 'equalsIgnoreCase', 'indexOf',
        'size', 'substring', 'toBoolean', 'toInteger', 'toLowerCase', 'toReal',
        'toUpperCase',
        # Collection, Set, OrderedSet, Bag and Sequence
        'append', 'asBag', 'asOrderedSet', 'asSequence', 'asSet', 'count',
        'excluding', 'excludes', 'excludesAll', 'first', 'flatten',
        'including', 'includes', 'includesAll', 'insertAt', 'intersection',
        'isEmpty', 'last', 'notEmpty', 'prepend', 'product', 'reverse',
        'selectByKind', 'selectByType', 'subOrderedSet', 'subSequence', 'sum',
        'symmetricDifference', 'union',
        # iterator expressions
        'any', 'closure', 'collect', 'collectNested', 'exists', 'forAll',
        'isUnique', 'iterate', 'one', 'reject', 'select', 'sortedBy',
        'conformsTo',
    )

    _member = r'(->|\.)(\s*)'

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            (r'--.*', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment'),
            (r"'", String.Single, 'string'),
            (r'"', String.Double, 'dstring'),
            (r'[0-9]+\.[0-9]+(?:[eE][+-]?[0-9]+)?|[0-9]+[eE][+-]?[0-9]+',
             Number.Float),
            (r'[0-9]+', Number.Integer),
            (r'@pre\b', Name.Builtin.Pseudo),
            # What follows ``.`` or ``->`` is the name of an operation or of a
            # property, even if it is a keyword, as in ``self.context``.
            (_member + regex_opt(_operations, suffix=r'(?=\s*\()'),
             bygroups(Operator, Whitespace, Name.Builtin)),
            (_member + r'([^\W\d]\w*)(?=\s*\()',
             bygroups(Operator, Whitespace, Name.Function.Call)),
            (_member + r'([^\W\d]\w*)',
             bygroups(Operator, Whitespace, Name.Attribute)),
            (words(_operators, suffix=r'\b'), Operator.Word),
            (words(_keywords, suffix=r'\b'), Keyword),
            (words(_types, suffix=r'\b'), Keyword.Type),
            (r'(?:true|false|null|invalid|self)\b', Name.Builtin.Pseudo),
            (r'[^\W\d]\w*(?=\s*\()', Name.Function.Call),
            (r'[^\W\d]\w*', Name),
            (r'->|\^\^|<>|<=|>=|::|\.\.|[-+*/=<>^|.]', Operator),
            (r'[\[\]{}(),:;]', Punctuation),
        ],
        # A string ends at the end of its line if it has no closing quote.
        'string': [
            (r"[^'\\\n]+", String.Single),
            (r'\\.?', String.Escape),
            (r"'", String.Single, '#pop'),
            default('#pop'),
        ],
        'dstring': [
            (r'[^"\\\n]+', String.Double),
            (r'\\.?', String.Escape),
            (r'"', String.Double, '#pop'),
            default('#pop'),
        ],
        'comment': [
            (r'[^*]+', Comment.Multiline),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'\*', Comment.Multiline),
        ],
    }
