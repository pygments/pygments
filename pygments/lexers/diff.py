"""
    pygments.lexers.diff
    ~~~~~~~~~~~~~~~~~~~~

    Lexers for diff/patch formats.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re
from bisect import bisect_right
from io import StringIO

from pygments.lexer import RegexLexer, include, bygroups
from pygments.token import Text, Comment, Operator, Keyword, Name, Generic, \
    Literal, Whitespace

__all__ = ['DiffLexer', 'DarcsPatchLexer', 'WDiffLexer']


class DiffLexer(RegexLexer):
    """
    Lexer for unified or context-style diffs or patches.

    Set the `language` option to a lexer alias to highlight code inside
    unified diff hunks. For example, ``-l diff -O language=python`` keeps
    the diff markers and highlights the removed and added Python code.

    .. versionchanged:: 2.22
       Added the `language` option.
    """

    name = 'Diff'
    aliases = ['diff', 'udiff']
    filenames = ['*.diff', '*.patch']
    mimetypes = ['text/x-diff', 'text/x-patch']
    url = 'https://en.wikipedia.org/wiki/Diff'
    version_added = ''

    _hunk = re.compile(r'^@@ -\d+(?:,(\d+))? \+\d+(?:,(\d+))? @@')
    _line_marker = {' ': Whitespace, '-': Generic.Deleted, '+': Generic.Inserted}

    tokens = {
        'root': [
            (r'( )(.*)(\n)', bygroups(Whitespace, Text, Whitespace)),
            (r'(!.*|---)(\n)', bygroups(Generic.Strong, Whitespace)),
            (r'((?:< |-).*)(\n)', bygroups(Generic.Deleted, Whitespace)),
            (r'((?:> |\+).*)(\n)', bygroups(Generic.Inserted, Whitespace)),
            (
                r'(@.*|\d(?:,\d+)?[acd]\d+(?:,\d+)?)(\n)',
                bygroups(Generic.Subheading, Whitespace),
            ),
            (r'((?:[Ii]ndex|diff).*)(\n)', bygroups(Generic.Heading, Whitespace)),
            (r'(=.*)(\n)', bygroups(Generic.Heading, Whitespace)),
            (r'(.*)(\n)', bygroups(Text, Whitespace)),
        ]
    }

    def __init__(self, **options):
        super().__init__(**options)
        self._code_lexer = None
        if options.get('language'):
            from pygments.lexers import get_lexer_by_name
            self._code_lexer = get_lexer_by_name(options['language'])

    def get_tokens_unprocessed(self, text, stack=('root',)):
        if self._code_lexer is None:
            yield from super().get_tokens_unprocessed(text, stack)
            return

        hunk = []
        old_left = new_left = offset = 0
        for line in StringIO(text):
            prefix = line[0]
            if hunk or old_left or new_left:
                if prefix in self._line_marker and (
                    (prefix == '+' or old_left) and (prefix == '-' or new_left)
                ):
                    hunk.append((offset, line))
                    old_left -= prefix != '+'
                    new_left -= prefix != '-'
                    offset += len(line)
                    continue
                if prefix == '\\' and hunk:
                    hunk.append((offset, line))
                    offset += len(line)
                    continue
                yield from self._highlight_hunk(hunk)
                hunk = []
                old_left = new_left = 0

            for pos, token, value in super().get_tokens_unprocessed(line, stack):
                yield offset + pos, token, value
            offset += len(line)
            header = self._hunk.match(line)
            if header:
                old_left, new_left = (int(count or '1') for count in header.groups())

        yield from self._highlight_hunk(hunk)

    def _highlight_hunk(self, hunk):
        if not hunk:
            return
        old_tokens = self._highlight_side(hunk, ' -')
        new_tokens = self._highlight_side(hunk, ' +')
        for offset, line in hunk:
            prefix = line[0]
            if prefix == '\\':
                # The marker can end the input without a newline, which the
                # rules in `tokens` require.
                marker = line.rstrip('\n')
                yield offset, Text, marker
                if marker != line:
                    yield offset + len(marker), Whitespace, '\n'
                continue
            yield offset, self._line_marker[prefix], prefix
            yield from (old_tokens if prefix == '-' else new_tokens)[offset]

    def _highlight_side(self, hunk, prefixes):
        rows = [(offset + 1, line[1:]) for offset, line in hunk if line[0] in prefixes]
        tokens = {offset - 1: [] for offset, _ in rows}
        if not rows:
            return tokens

        # Lex each side as a continuous fragment, then restore each token's
        # position in the diff and split tokens that cross line boundaries.
        starts = [0]
        for _, line in rows:
            starts.append(starts[-1] + len(line))
        source = ''.join(line for _, line in rows)
        for position, token, value in self._code_lexer.get_tokens_unprocessed(source):
            index = bisect_right(starts, position) - 1
            start = position
            end = start + len(value)
            while position < end:
                offset, _ = rows[index]
                stop = min(end, starts[index + 1])
                tokens[offset - 1].append(
                    (offset + position - starts[index], token, value[position - start:stop - start])
                )
                position = stop
                index += 1
        return tokens

    def analyse_text(text):
        if text[:7] == 'Index: ':
            return True
        if text[:5] == 'diff ':
            return True
        if text[:4] == '--- ':
            return 0.9


class DarcsPatchLexer(RegexLexer):
    """
    DarcsPatchLexer is a lexer for the various versions of the darcs patch
    format.  Examples of this format are derived by commands such as
    ``darcs annotate --patch`` and ``darcs send``.
    """

    name = 'Darcs Patch'
    aliases = ['dpatch']
    filenames = ['*.dpatch', '*.darcspatch']
    url = 'https://darcs.net'
    version_added = '0.10'

    DPATCH_KEYWORDS = ('hunk', 'addfile', 'adddir', 'rmfile', 'rmdir', 'move',
                       'replace')

    tokens = {
        'root': [
            (r'<', Operator),
            (r'>', Operator),
            (r'\{', Operator),
            (r'\}', Operator),
            (r'(\[)((?:TAG )?)(.*)(\n)(.*)(\*\*)(\d+)(\s?)(\])',
             bygroups(Operator, Keyword, Name, Whitespace, Name, Operator,
                      Literal.Date, Whitespace, Operator)),
            (r'(\[)((?:TAG )?)(.*)(\n)(.*)(\*\*)(\d+)(\s?)',
             bygroups(Operator, Keyword, Name, Whitespace, Name, Operator,
                      Literal.Date, Whitespace), 'comment'),
            (r'New patches:', Generic.Heading),
            (r'Context:', Generic.Heading),
            (r'Patch bundle hash:', Generic.Heading),
            (r'^([^\S\n]*)({})(.*)(\n)'.format('|'.join(DPATCH_KEYWORDS)),
                bygroups(Whitespace, Keyword, Text, Whitespace)),
            (r'\+', Generic.Inserted, "insert"),
            (r'-', Generic.Deleted, "delete"),
            (r'(.*)(\n)', bygroups(Text, Whitespace)),
        ],
        'comment': [
            (r'[^\]].*\n', Comment),
            (r'\]', Operator, "#pop"),
        ],
        'specialText': [            # darcs add [_CODE_] special operators for clarity
            (r'\n', Whitespace, "#pop"),  # line-based
            (r'\[_[^_]*_]', Operator),
        ],
        'insert': [
            include('specialText'),
            (r'\[', Generic.Inserted),
            (r'[^\n\[]+', Generic.Inserted),
        ],
        'delete': [
            include('specialText'),
            (r'\[', Generic.Deleted),
            (r'[^\n\[]+', Generic.Deleted),
        ],
    }


class WDiffLexer(RegexLexer):
    """
    A wdiff lexer.

    Note that:

    * It only works with normal output (without options like ``-l``).
    * If the target files contain "[-", "-]", "{+", or "+}",
      especially they are unbalanced, the lexer will get confused.
    """

    name = 'WDiff'
    url = 'https://www.gnu.org/software/wdiff/'
    aliases = ['wdiff']
    filenames = ['*.wdiff']
    mimetypes = []
    version_added = '2.2'

    flags = re.MULTILINE | re.DOTALL

    # We can only assume "[-" after "[-" before "-]" is `nested`,
    # for instance wdiff to wdiff outputs. We have no way to
    # distinct these marker is of wdiff output from original text.

    ins_op = r"\{\+"
    ins_cl = r"\+\}"
    del_op = r"\[\-"
    del_cl = r"\-\]"
    normal = r'[^{}[\]+-]+'  # for performance
    tokens = {
        'root': [
            (ins_op, Generic.Inserted, 'inserted'),
            (del_op, Generic.Deleted, 'deleted'),
            (normal, Text),
            (r'.', Text),
        ],
        'inserted': [
            (ins_op, Generic.Inserted, '#push'),
            (del_op, Generic.Inserted, '#push'),
            (del_cl, Generic.Inserted, '#pop'),

            (ins_cl, Generic.Inserted, '#pop'),
            (normal, Generic.Inserted),
            (r'.', Generic.Inserted),
        ],
        'deleted': [
            (del_op, Generic.Deleted, '#push'),
            (ins_op, Generic.Deleted, '#push'),
            (ins_cl, Generic.Deleted, '#pop'),

            (del_cl, Generic.Deleted, '#pop'),
            (normal, Generic.Deleted),
            (r'.', Generic.Deleted),
        ],
    }
