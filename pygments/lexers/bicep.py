"""
    pygments.lexers.bicep
    ~~~~~~~~~~~~~~~~~~~~~

    Lexer for Bicep, the language of Azure Resource Manager templates.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import ExtendedRegexLexer, bygroups, include, words
from pygments.token import Comment, Error, Keyword, Name, Number, Operator, \
    Punctuation, String, Whitespace

__all__ = ['BicepLexer']


class BicepLexer(ExtendedRegexLexer):
    """
    Lexer for Bicep files (``.bicep``) and parameter files (``.bicepparam``).
    """
    name = 'Bicep'
    url = 'https://learn.microsoft.com/azure/azure-resource-manager/bicep/'
    aliases = ['bicep', 'bicepparam']
    filenames = ['*.bicep', '*.bicepparam']
    version_added = '2.22'

    def _directive(self, match, ctx):
        # A directive is only valid after whitespace at the start of a line.
        line_start = ctx.text.rfind('\n', 0, match.start()) + 1
        if ctx.text[line_start:match.start()].strip(' \t'):
            yield match.start(), Error, '#'
            ctx.pos = match.start() + 1
            return
        yield match.start(), Comment.Preproc, match.group()
        ctx.pos = match.end()

    def _end_template_line(self, match, ctx):
        # A newline inside an interpolated string ends the string.
        ctx.stack[:] = ['root']
        if hasattr(ctx, '_bicep_ml_dollars'):
            ctx._bicep_ml_dollars.clear()
        yield match.start(), Whitespace, match.group()
        ctx.pos = match.end()

    def _multiline_string_open(self, match, ctx):
        # The number of leading '$' characters selects which '${' sequences
        # start an interpolation hole; without '$' the string is literal.
        if not hasattr(ctx, '_bicep_ml_dollars'):
            ctx._bicep_ml_dollars = []
        ctx._bicep_ml_dollars.append(len(match.group(1)))
        ctx.stack.append('multiline-string')
        yield match.start(), String, match.group()
        ctx.pos = match.end()

    def _multiline_string_close(self, match, ctx):
        ctx.stack.pop()
        ctx._bicep_ml_dollars.pop()
        yield match.start(), String, match.group()
        ctx.pos = match.end()

    def _multiline_interpolation(self, match, ctx):
        dollars = len(match.group()) - 1
        needed = ctx._bicep_ml_dollars[-1]
        if needed and dollars >= needed:
            extra = dollars - needed
            if extra:
                yield match.start(), String, match.group()[:extra]
            ctx.stack.append('interpolation')
            yield match.start() + extra, String.Interpol, match.group()[extra:]
        else:
            yield match.start(), String, match.group()
        ctx.pos = match.end()

    # Syntax, keywords, types, and operators follow the Bicep language
    # reference:
    # https://learn.microsoft.com/azure/azure-resource-manager/bicep/file
    # https://learn.microsoft.com/azure/azure-resource-manager/bicep/data-types
    # https://learn.microsoft.com/azure/azure-resource-manager/bicep/operators
    tokens = {
        'root': [
            (r'#(?:disable-next-line|disable-diagnostics|restore-diagnostics)\b'
             r'(?:[ \t]+[A-Za-z0-9_-]+)*', _directive),
            (r'\s+', Whitespace),
            (r'//[^\r\n]*', Comment.Single),
            (r'/\*', Comment.Multiline, 'comment'),
            (r"(\$*)'''", _multiline_string_open),
            (r"'", String, 'string'),
            (r'@[A-Za-z_][A-Za-z0-9_]*(?:\.[A-Za-z_][A-Za-z0-9_]*)*',
             Name.Decorator),
            (r'(?<=\.)[A-Za-z_][A-Za-z0-9_]*', Name),
            (r'(?<=\.\?)[A-Za-z_][A-Za-z0-9_]*', Name),
            (r'(?<=::)[A-Za-z_][A-Za-z0-9_]*', Name),
            (r'[A-Za-z_][A-Za-z0-9_]*(?=\s*:)', Name),
            (r'(using)([ \t]+)(none)\b',
             bygroups(Keyword, Whitespace, Keyword.Constant)),
            (words(('resource', 'module', 'param', 'var', 'output',
                    'targetScope', 'metadata', 'type', 'func', 'import',
                    'using', 'extends', 'assert', 'existing', 'extension',
                    'extensionConfig', 'test', 'if', 'for', 'in', 'as',
                    'with', 'from'), suffix=r'\b'),
             Keyword),
            (words(('string', 'int', 'bool', 'object', 'array', 'any',
                    'resourceInput', 'resourceOutput'),
                   suffix=r'\b'), Keyword.Type),
            (words(('true', 'false', 'null'), suffix=r'\b'),
             Keyword.Constant),
            (r'[A-Za-z_][A-Za-z0-9_]*(?=\s*\()', Name.Function),
            (r'[A-Za-z_][A-Za-z0-9_]*', Name),
            (r'[0-9]+', Number.Integer),
            (r'==|!=|=~|!~|>=|<=|&&|\|\||\?\?|=>|\.\.\.|\.\?|::', Operator),
            (r'[+\-*/%<>!?=|^]', Operator),
            (r'[;:{}()\[\],.]', Punctuation),
            # Consume a whole run of '$' so a long run is not re-scanned by
            # the multiline string rule at every position.
            (r'\$+', Error),
        ],
        # An unterminated comment ends with the text.
        'comment': [
            (r'\*/', Comment.Multiline, '#pop'),
            (r'[^*]+', Comment.Multiline),
            (r'\*', Comment.Multiline),
        ],
        # A string cannot span lines, so an unterminated one ends with its line.
        'string': [
            (r"'", String, '#pop'),
            (r'\r\n|\r|\n', _end_template_line),
            (r'\$\{', String.Interpol, 'interpolation'),
            (r'\\(?:u\{[0-9a-fA-F]+\}|\$\{|.)', String.Escape),
            (r"[^'\\$\r\n]+", String),
            (r'\$(?!\{)[^\\\'\r\n$]*', String),
            (r'[\\$]', String),
        ],
        # Triple-quoted strings are literal unless prefixed with one or more
        # '$' characters. In that case, as in the Bicep lexer, a run of at
        # least that many '$' characters followed by '{' starts an
        # interpolation hole using the last N dollars; extra dollars are
        # literal.
        'multiline-string': [
            (r"'{3,}", _multiline_string_close),
            (r'\$+\{', _multiline_interpolation),
            (r"[^'$]+", String),
            (r"\$+(?!\{)[^'$]*", String),
            (r"'{1,2}", String),
        ],
        'interpolation': [
            (r'\}', String.Interpol, '#pop'),
            (r'\{', Punctuation, 'braces'),
            (r'\r\n|\r|\n', _end_template_line),
            include('root'),
        ],
        'braces': [
            (r'\}', Punctuation, '#pop'),
            (r'\{', Punctuation, '#push'),
            (r'\r\n|\r|\n', _end_template_line),
            include('root'),
        ],
    }
