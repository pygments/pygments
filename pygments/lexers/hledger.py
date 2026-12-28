"""
    pygments.lexers.hledger
    ~~~~~~~~~~~~~~~~~~~~~~~

    Lexer for hledger journals.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, default, include, words
from pygments.token import Comment, Keyword, Literal, Name, Number, \
    Operator, Punctuation, String, Text, Whitespace

__all__ = ['HledgerLexer']

# Whitespace within a line
_WS = r'[^\S\n]'

_DATE = r'(?:\d{4}[-/.])?\d{1,2}[-/.]\d{1,2}(?!\d)'
_BRACKETED_DATE = rf'\[(?:{_DATE}(?:={_DATE})?|={_DATE})\]'

# Account names and period expressions can contain single spaces, and end at
# two or more.  A semicolon after a single space is a part of the account name.
_ACCOUNT = rf'[^\s;]\S*(?:{_WS}\S+)*'
_PERIOD = rf'[^\s;]+(?:{_WS}[^\s;]+)*'

# Free text up to a comment or the end of the line
_TEXT = r'[^\s;](?:[^;\n]*[^\s;])?'

# Bracketed dates count anywhere in a comment, even within a word or a tag.
_WORD = rf'(?:[^\s:,\[]|(?!{_BRACKETED_DATE})\[)+'
_TAG_VALUE = rf'(?:[^,\n\[]|(?!{_BRACKETED_DATE})\[)'
_TAG_VALUE_END = rf'(?:(?<!\s)|(?={_BRACKETED_DATE}))'

# Comment text up to the next tag or bracketed date
_COMMENT = rf'(?:{_WORD}(?=[\s,]|\Z|{_BRACKETED_DATE})|{_WS}+|[:,])'

_GROUP_SPACE = r'[ \u00a0\u2002\u2003\u2008\u2009\u202f\u205f]'
_EXPONENT = r'(?:[eE][-+]?\d+)?'
_QUANTITY = (rf'\d+(?:{_GROUP_SPACE}\d+)+(?:[.,]\d*)?{_EXPONENT}'
             rf"|\.?\d(?:[\d,.]|['_]\d)*{_EXPONENT}")
_SYMBOL_START = r'[^\d\s"@;#=()\[\]{}.,+\-*~|/]'
_SYMBOL = rf'{_SYMBOL_START}(?:{_SYMBOL_START}|/)*'


class HledgerLexer(RegexLexer):
    """
    Lexer for journals of the hledger plain text accounting tool.
    """

    name = 'hledger'
    url = 'https://hledger.org/hledger.html#journal'
    aliases = ['hledger']
    filenames = ['*.hledger', '*.journal']
    version_added = '2.22'

    # Apart from "comment-block" and "python", the states that are entered from
    # "root" leave the newline at the end of the line to it.
    tokens = {
        'root': [
            (r'\n', Whitespace),
            (r'[;#*][^\n]*', Comment.Single),
            (rf'comment{_WS}*$', Comment.Multiline, 'comment-block'),
            (rf'({_DATE})(=)({_DATE})',
             bygroups(Literal.Date, Operator, Literal.Date), 'transaction'),
            (_DATE, Literal.Date, 'transaction'),
            (rf'(~)({_WS}*)({_PERIOD})', bygroups(Keyword, Whitespace, String),
             'transaction'),
            (rf'(=)({_WS}*)({_TEXT})', bygroups(Keyword, Whitespace, String),
             'line-end'),
            include('directives'),
            (rf'{_WS}+', Whitespace, 'posting'),
            (r'[^\n]+', Text),
        ],
        'comment-block': [
            (rf'end comment{_WS}*$', Comment.Multiline, '#pop'),
            (r'[^\n]+', Comment.Multiline),
            (r'\n', Comment.Multiline),
        ],

        'directives': [
            (r'[!@](?=[a-zA-Z])', Keyword),
            (rf'(P)({_WS}+)({_DATE})',
             bygroups(Keyword, Whitespace, Literal.Date), 'price'),
            (rf'(account)({_WS}+)({_ACCOUNT})',
             bygroups(Keyword, Whitespace, Name.Variable), 'subdirectives'),
            (rf'(apply{_WS}+account)({_WS}+)({_ACCOUNT})',
             bygroups(Keyword, Whitespace, Name.Variable), 'line-end'),
            (rf'(payee)({_WS}+)({_TEXT})',
             bygroups(Keyword, Whitespace, String), 'subdirectives'),
            (rf'(tag)({_WS}+)([^\s:,]+)',
             bygroups(Keyword, Whitespace, Name.Attribute), 'subdirectives'),
            (rf'(include)({_WS}+)({_TEXT})',
             bygroups(Keyword, Whitespace, String), 'subdirectives'),
            (rf'(commodity)({_WS}+)', bygroups(Keyword, Whitespace),
             'commodity'),
            (rf'(D)({_WS}+)', bygroups(Keyword, Whitespace), 'amount'),
            (rf'(decimal-mark)({_WS}+)([.,])',
             bygroups(Keyword, Whitespace, Punctuation), 'line-end'),
            (rf'(apply{_WS}+year|year|Y)({_WS}*)(\d+)',
             bygroups(Keyword, Whitespace, Literal.Date), 'line-end'),
            (rf'(assert)({_WS}+)(none|some)(?!\S)',
             bygroups(Keyword, Whitespace, Keyword), 'assert'),
            (rf'(alias)({_WS}+)', bygroups(Keyword, Whitespace), 'alias'),
            (rf'end{_WS}+(?:aliases|apply{_WS}+(?:account|year))(?!\S)', Keyword,
             'line-end'),
            (rf'python{_WS}*$', Keyword, 'python'),
            # Ledger directives that hledger accepts and ignores
            (rf'end{_WS}+(?:apply{_WS}+)?tag(?!\S)', Keyword, 'argument'),
            (words(('A', 'C', 'N', 'apply fixed', 'apply tag', 'bucket',
                    'capture', 'check', 'define', 'end apply fixed', 'eval',
                    'expr', 'value'), suffix=r'(?!\S)'),
             Keyword, 'argument'),
            (r'--(?=\S)', Keyword, 'argument'),
        ],
        'argument': [
            (rf'{_WS}+', Whitespace),
            (r'[^\n]+', String),
            default('#pop'),
        ],
        'alias': [
            (rf'/(?:\\.|[^/\\\n])+/(?={_WS}*=)', String.Regex),
            (r'[^\s=](?:[^=\n]*[^\s=])?', Name.Variable),
            (rf'(=)({_WS}*)([^\n]*)', bygroups(Operator, Whitespace, String)),
            (rf'{_WS}+', Whitespace),
            default('#pop'),
        ],
        'assert': [
            (rf'(\n{_WS}+)(skip)({_WS}+)({_PERIOD})',
             bygroups(Whitespace, Keyword, Whitespace, String)),
            (rf'\n{_WS}+(?=;)', Whitespace),
            (_PERIOD, String),
            include('line-end'),
        ],
        'commodity': [
            (rf'(\n{_WS}+)(format)({_WS}+)',
             bygroups(Whitespace, Keyword, Whitespace)),
            include('indented-lines'),
            include('amount'),
        ],
        'subdirectives': [
            include('indented-lines'),
            include('line-end'),
        ],
        'indented-lines': [
            (rf'\n{_WS}+(?=;)', Whitespace),
            (rf'(\n{_WS}+)([^\s;]+)({_WS}*)([^\n]*)',
             bygroups(Whitespace, Keyword, Whitespace, String)),
        ],
        # Consumes the indented and blank lines that follow the directive.
        'python': [
            (r'\n', Whitespace),
            (rf'{_WS}+[^\n]*', Text),
            default('#pop'),
        ],

        'transaction': [
            (r'[*!]', Keyword),
            (r'(\()([^)\n]*)(\))', bygroups(Punctuation, String, Punctuation),
             'description'),
            include('description'),
        ],
        'description': [
            (_TEXT, String),
            include('line-end'),
        ],
        'posting': [
            include('comments'),
            (rf'([*!])({_WS}*)', bygroups(Keyword, Whitespace)),
            (rf'(\()([^()\n]+)(\))(?={_WS}{{2}}|{_WS}*$)',
             bygroups(Punctuation, Name.Variable, Punctuation), 'amount'),
            (rf'(\[)([^\[\]\n]+)(\])(?={_WS}{{2}}|{_WS}*$)',
             bygroups(Punctuation, Name.Variable, Punctuation), 'amount'),
            (_ACCOUNT, Name.Variable, 'amount'),
            default('#pop'),
        ],

        # Before a quantity: parentheses belong to an arithmetic expression.
        'amount': [
            (_QUANTITY, Number, 'after-quantity'),
            (r'[-+*/]', Operator),
            (r'\(@@?\)', Operator),
            (r'[()]', Punctuation),
            include('amount-common'),
        ],
        # After a quantity: parentheses belong to an annotation, or close an
        # expression.  An operator starts the next amount.
        'after-quantity': [
            (r'[-+*/]|\(@@?\)|@@?|==?\*?', Operator, '#pop'),
            (r'\(\([^()\n]*\)\)', String.Other),
            (r'(\()([^()\n]*)(\))', bygroups(Punctuation, String, Punctuation)),
            (r'[()]', Punctuation),
            (rf'(\[)({_WS}*)({_DATE})({_WS}*)(\])',
             bygroups(Punctuation, Whitespace, Literal.Date, Whitespace,
                      Punctuation)),
            (r'\{\{?', Punctuation, 'cost-basis'),
            (_QUANTITY, Number),
            include('amount-common'),
        ],
        'amount-common': [
            (r'@@?|==?\*?', Operator),
            (r'"[^"\n]*"', Keyword.Type),
            (_SYMBOL, Keyword.Type),
            include('line-end'),
        ],
        'cost-basis': [
            (r'\}\}?', Punctuation, '#pop'),
            (r',', Punctuation),
            (r'\d{4}-\d{1,2}-\d{1,2}(?!\d)', Literal.Date),
            (rf'({_QUANTITY})({_WS}*)("[^"\n]*")',
             bygroups(Number, Whitespace, Keyword.Type)),
            (rf'"[^"\n]*"(?={_WS}*[,}}])', String),
            (_QUANTITY, Number),
            (r'[-+]', Operator),
            include('amount-common'),
        ],
        'price': [
            (r'\d{2}:\d{2}(?::\d{2}(?:\.\d+)?)?(?:[-+]\d{2}:?\d{2}|Z)?',
             Literal.Date),
            include('amount'),
        ],

        'line-end': [
            (rf'{_WS}+', Whitespace),
            include('comments'),
            (r'[^\s;]', Text),
            default('#pop'),
        ],
        'comments': [
            (rf';{_COMMENT}*', Comment.Single, 'comment'),
        ],
        'comment': [
            (_BRACKETED_DATE, Literal.Date),
            (rf'{_WORD}:{_TAG_VALUE}*{_TAG_VALUE_END}', Name.Attribute, 'tag'),
            (rf'{_COMMENT}+', Comment.Single),
            default('#pop'),
        ],
        # The rest of a tag value that contains a bracketed date
        'tag': [
            (_BRACKETED_DATE, Literal.Date),
            (rf'{_TAG_VALUE}+{_TAG_VALUE_END}', Name.Attribute),
            default('#pop'),
        ],
    }
