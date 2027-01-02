"""
    Lexer running time tests
    ~~~~~~~~~~~~~~~~~~~~~~~~

    Feeds every lexer with long inputs that are typical triggers for
    super-linear regex backtracking (long words, long runs of digits or
    whitespace, ...) and checks that quadrupling the input size does not
    increase the running time by much more than that factor.

    This is expensive (a few minutes), so it is skipped unless run with
    ``pytest --blowup tests/test_blowup.py`` or ``tox -e blowup``, e.g.
    before a release.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import signal
import time

import pytest

from pygments.lexers import get_all_lexers, find_lexer_class

# Input size and the factor by which it is increased.
SIZE = 3000
FACTOR = 4
# Only lexers that need longer than this for the large input are examined.
MIN_SECONDS = 0.25
# Linear is a factor of 4, quadratic one of 16.
MAX_SLOWDOWN = 8
# Lexing a few thousand characters takes milliseconds: a run that needs this
# many seconds is stopped, and counts as slow without further measuring.
TIMEOUT = 2

PAYLOADS = {
    'word': lambda n: 'a' * n,
    'word and punctuation': lambda n: 'a' * n + ';',
    'dotted word and punctuation': lambda n: ' .' + 'a' * n + '!',
    'words': lambda n: 'aa ' * (n // 3),
    'digits': lambda n: '1' * n,
    'dotted word': lambda n: 'a.' * (n // 2),
    'dotted digits': lambda n: '1.' * (n // 2),
    'dotted number': lambda n: '1.1' * (n // 3),
    'colons': lambda n: 'a:' * (n // 2),
    'angle brackets': lambda n: '<a' * (n // 2),
    'square brackets': lambda n: 'a[]' * (n // 3),
    'unclosed square brackets': lambda n: 'a[' * (n // 2),
    'letters and dollar signs': lambda n: 'a$' * (n // 2),
    'dollar signs': lambda n: '$' * n,
    'opening brackets': lambda n: '[' * n * 2,
    'comment openers': lambda n: '/* ' * (n // 3),
    'nested comment openers': lambda n: '/+' * (n // 2),
    'ML comment openers': lambda n: '(*' * (n // 2),
    'opening braces': lambda n: '{' * n * 2,
    'Haskell comment openers': lambda n: '{-' * (n // 2),
    'template comment openers': lambda n: '{#' * (n // 2),
    'SGML comment openers': lambda n: '<!--' * (n // 4),
    'Lisp comment openers': lambda n: '#|' * (n // 2),
    'Lua comment openers': lambda n: '--[[' * (n // 4),
    'MATLAB comment openers': lambda n: '%{\n' * (n // 3),
    'Ruby comment openers': lambda n: '=begin\n' * (n // 7),
    'PowerShell comment openers': lambda n: '<#' * (n // 2),
    'Julia comment openers': lambda n: '#=' * (n // 2),
    'triple double quotes': lambda n: '"""' * (n // 3),
    'double quotes': lambda n: '"' * n,
    'single quotes': lambda n: "'" * n,
    'escaped double quotes': lambda n: '\\"' * (n // 2),
    'escaped single quotes': lambda n: "\\'" * (n // 2),
    'escaped backslashes and quotes': lambda n: '\\\\"' * (n // 3),
    'escaped backslashes and escaped quotes': lambda n: '\\\\\\"' * (n // 4),
    'JSON with escaped quotes': lambda n: r'{\"id\": 1, \"a\": \"b\"}, ' * (n // 27),
    'quote and escapes': lambda n: "'" + '\\1' * (n // 2),
    'quotes and backslashes': lambda n: '"\'' + '\\' * n,
    'URL and dots': lambda n: 'http://a' + '.' * n + ' ',
    'URL schemes': lambda n: 'https:' * (n // 6),
    'closing braces': lambda n: '}' * n,
    'backticks': lambda n: '`' * n,
    'capital letters': lambda n: 'S' * n + 'L' * n,
    'zeros': lambda n: '0' * n,
    'underscores': lambda n: '_' * n,
    'number signs': lambda n: '#' * n,
    'opening angle brackets': lambda n: '<' * n * 2,
    'angle brackets and digits': lambda n: '<1' * (n // 2),
    'ampersands without words': lambda n: '&' * n,
    'percent signs': lambda n: '%' * n * 2,
    'colons without words': lambda n: ':' * n * 2,
    'exclamation marks': lambda n: '!' * n * 2,
    'slashes': lambda n: '/' * n * 4,
    'quote and word': lambda n: "'" + 'a' * n,
    'at sign and word': lambda n: '@' + 'a' * n,
    'ampersands': lambda n: 'a&' * (n // 2),
    'semicolon and word': lambda n: ';' + 'a' * n,
    'bracket and word': lambda n: '[' + 'a' * n,
    'word and underscore': lambda n: 'a' * n + '_',
    'colons and blanks': lambda n: '::' + ' ' * n,
    'assignment and blanks': lambda n: ':=' + ' ' * n,
    'quoted word and blanks': lambda n: '="' + ' ' * n,
    'blanks': lambda n: ' ' * n + 'a',
    'blank lines': lambda n: ' \n' * n,
    'blank tabbed lines': lambda n: ' \t\n' * (n // 3),
    'word in a block': lambda n: 'a {' + 'b' * n,
    'hyphenated words in a block': lambda n: 'a {' + 'b-' * (n // 2),
    'dashes in a call': lambda n: 'a { b: cc(' + '-' * n,
    'unclosed calls': lambda n: 'a { b: ' + 'url(' * (n // 4),
    'colons before a brace': lambda n: 'a { ' + 'x: ' * (n // 3) + '{',
    'unterminated here-documents': lambda n: 'cat <<EOF\n' * (n // 10),
    'word after a here-document operator': lambda n: '<<' + 'a' * n,
    'block comments after a keyword': lambda n: 'type ' + '--[[ ]] ' * (n // 8),
    'template expression openers': lambda n: '${' * (n // 2),
    'template tag openers': lambda n: '{%' * (n // 2),
    'opening parentheses': lambda n: '(' * n,
}


class Timeout(Exception):
    pass


def _alarm(signum, frame):
    raise Timeout


def _time(lexer, text):
    """Best time of two runs of lexing `text`, capped at TIMEOUT."""
    best = float('inf')
    for _ in range(2):
        signal.setitimer(signal.ITIMER_REAL, TIMEOUT)
        start = time.perf_counter()
        try:
            for _ in lexer.get_tokens(text):
                pass
        except Timeout:
            return float(TIMEOUT)
        finally:
            signal.setitimer(signal.ITIMER_REAL, 0)
        best = min(best, time.perf_counter() - start)
        if best < MIN_SECONDS / MAX_SLOWDOWN:
            break
    return best


def _lexer_names():
    # Lexers from plugins are not ours to fix.
    return sorted(name for name, _, _, _ in get_all_lexers()
                  if find_lexer_class(name).__module__.startswith('pygments.'))


@pytest.fixture(autouse=True)
def _require_blowup(request):
    if not request.config.getoption('--blowup'):
        pytest.skip('slow, run with --blowup')
    if not hasattr(signal, 'setitimer'):
        pytest.skip('needs signal.setitimer')
    previous = signal.signal(signal.SIGALRM, _alarm)
    yield
    signal.signal(signal.SIGALRM, previous)


def _is_slow(small, large):
    # A time at the limit is only a lower bound, which can hide the ratio.
    return large >= TIMEOUT or (
        large > MIN_SECONDS and large / max(small, 1e-4) > MAX_SLOWDOWN)


def _slowness(lexer, make):
    """
    Describe how the lexer is super-linear on the texts from `make`, or
    return `None` if it is not.
    """
    small = _time(lexer, make(SIZE))
    if small >= TIMEOUT:
        return f'more than {TIMEOUT}s for {SIZE} characters'
    large = _time(lexer, make(SIZE * FACTOR))
    if not _is_slow(small, large):
        return None
    # Look again, in case something else on the machine was busy.
    small = _time(lexer, make(SIZE))
    large = _time(lexer, make(SIZE * FACTOR))
    if not _is_slow(small, large):
        return None
    return (f'{small:.2f}s for {SIZE} characters, '
            f'{large:.2f}s for {SIZE * FACTOR}')


@pytest.mark.parametrize('name', _lexer_names())
def test_running_time(name):
    lexer = find_lexer_class(name)()
    slow = [f'{what}: {how}' for what, make in PAYLOADS.items()
            if (how := _slowness(lexer, make))]
    assert not slow, f'{name} is super-linear on ' + '; '.join(slow)


@pytest.mark.parametrize('make', [
    lambda n: '%%\n' + r'\a' * n + '!',
    lambda n: '%%\n<' + 'a' * n,
    lambda n: '%%\n[' + 'a' * n,
    lambda n: '%%\n"' + 'a' * n,
    lambda n: '%%\n(?x:' + ' (' * n,
    lambda n: '%%\n(?#' + 'a' * n,
    lambda n: '%{\n' + 'a' * n,
    lambda n: '%%\nfoo {' + 'a' * n,
    lambda n: '%%\n%%\n' + 'a' * n,
])
def test_flex_running_time(make):
    lexer = find_lexer_class('Flex')()
    assert (slow := _slowness(lexer, make)) is None, slow


@pytest.mark.parametrize(('name', 'make'), [
    ('Magik', lambda n: '_method ' + 'a' * n + '!'),
    ('MoonBit', lambda n: 'impl[X] Trait for T with ' + 'a' * n + '!'),
    ('Kusto', lambda n: 'print ' + 'a' * n + ' ' * n + '!'),
    ('Hare', lambda n: 'fn ' + 'a' * n + ' ' * n + '!'),
    ('Java', lambda n: 'x.' + 'a' * n + ' ' * n + '!'),
    ('Groovy', lambda n: 'x.' + 'a' * n + ' ' * n + '!'),
    ('Kotlin', lambda n: 'x.' + 'a' * n + ' ' * n + '!'),
    ('JavaScript', lambda n: 'x.' + 'a' * n + ' ' * n + '!'),
    ('Dart', lambda n: 'x.' + 'a' * n + ' ' * n + '!'),
    ('VB.net', lambda n: 'F(' + 'a' * n + ' ' * n + '!'),
])
def test_call_detection_running_time(name, make):
    lexer = find_lexer_class(name)()
    assert (slow := _slowness(lexer, make)) is None, f'{name}: {slow}'
