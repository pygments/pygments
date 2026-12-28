"""
    Pygments regex lexer tests
    ~~~~~~~~~~~~~~~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import pickle
import threading

import pytest

from pygments import lexers
from pygments.token import Error, Text, Whitespace
from pygments.lexer import RegexLexer, combined, default
from pygments.util import Future


@pytest.fixture(scope='module')
def lexer():
    yield MyLexer()


class MyLexer(RegexLexer):
    """Test tuple state transitions including #pop."""
    tokens = {
        'root': [
            ('a', Text.Root, 'rag'),
            ('e', Text.Root),
            ('#', Text.Root, '#pop'),
            ('@', Text.Root, ('#pop', '#pop')),
            default(('beer', 'beer'))
        ],
        'beer': [
            ('d', Text.Beer, ('#pop', '#pop')),
        ],
        'rag': [
            ('b', Text.Rag, '#push'),
            ('c', Text.Rag, ('#pop', 'beer')),
        ],
    }


def test_tuple(lexer):
    toks = list(lexer.get_tokens_unprocessed('abcde'))
    assert toks == [
        (0, Text.Root, 'a'), (1, Text.Rag, 'b'), (2, Text.Rag, 'c'),
        (3, Text.Beer, 'd'), (4, Text.Root, 'e')]


def test_multiline(lexer):
    toks = list(lexer.get_tokens_unprocessed('a\ne'))
    assert toks == [
        (0, Text.Root, 'a'), (1, Whitespace, '\n'), (2, Text.Root, 'e')]


def test_default(lexer):
    toks = list(lexer.get_tokens_unprocessed('d'))
    assert toks == [(0, Text.Beer, 'd')]


def test_pop_empty_regular(lexer):
    toks = list(lexer.get_tokens_unprocessed('#e'))
    assert toks == [(0, Text.Root, '#'), (1, Text.Root, 'e')]


def test_pop_empty_tuple(lexer):
    toks = list(lexer.get_tokens_unprocessed('@e'))
    assert toks == [(0, Text.Root, '@'), (1, Text.Root, 'e')]


class Hook(Future):
    """Stands in for a regex, calls back when the rule is preprocessed."""

    def __init__(self, callback):
        self.callback = callback

    def get(self):
        self.callback()
        return 'h'


def test_concurrent_first_instantiation():
    other_started = threading.Event()
    main_done = threading.Event()
    results = []

    def at_start():
        # Only reached by the other thread if it preprocesses the token
        # definitions while the main thread is still at it.
        if threading.current_thread() is other:
            other_started.set()
            main_done.wait(5)

    def half_way():
        if threading.current_thread() is not other:
            other.start()
            other_started.wait(0.1)

    class ThreadedLexer(RegexLexer):
        tokens = {
            'root': [
                (Hook(at_start), Error),
                ('a', Text.Root, combined('x', 'y')),
                (Hook(half_way), Error),
                ('b', Text.Root, combined('y', 'z')),
            ],
            'x': [('x', Text.X, '#pop')],
            'y': [('y', Text.Y, '#pop')],
            'z': [('z', Text.Z, '#pop')],
        }

    def run():
        results.append(list(ThreadedLexer().get_tokens_unprocessed('ax')))

    other = threading.Thread(target=run)
    expected = [(0, Text.Root, 'a'), (1, Text.X, 'x')]
    try:
        assert list(ThreadedLexer().get_tokens_unprocessed('ax')) == expected
    finally:
        main_done.set()
        other.join()
    assert results == [expected]


def test_instances_of_a_variant_lexer_share_the_token_tables():
    from pygments.lexers import CSharpLexer
    assert CSharpLexer()._tokens is CSharpLexer()._tokens
    assert CSharpLexer(unicodelevel='none')._tokens is not CSharpLexer()._tokens


def forget_tokens(monkeypatch, cls):
    """A fresh process unpickles a lexer of a class that was never used."""
    for name in ('_tokens', '_all_tokens', '_tmpname'):
        if name in cls.__dict__:
            monkeypatch.delattr(cls, name)


class PickleLexer(MyLexer):
    init_calls = 0

    def __init__(self, **options):
        type(self).init_calls += 1
        super().__init__(**options)
        self.marker = ['preserved']


class SlottedPickleLexer(PickleLexer):
    __slots__ = ('marker',)
    tokens = {'root': [('z', Text.Child)]}


@pytest.mark.parametrize('protocol', [2, pickle.HIGHEST_PROTOCOL])
def test_pickle_in_a_fresh_process(monkeypatch, protocol):
    text = 'echo "hello"\n'
    original = lexers.BashLexer(stripnl=False, ensurenl=False, tabsize=4)
    original.add_filter('tokenmerge')
    expected = list(original.get_tokens(text))
    payload = pickle.dumps(original, protocol=protocol)
    forget_tokens(monkeypatch, lexers.BashLexer)

    restored = pickle.loads(payload)
    assert list(restored.get_tokens(text)) == expected
    assert restored.options == original.options
    assert len(restored.filters) == 1


def test_pickle_does_not_initialize_again(monkeypatch):
    original = PickleLexer(ensurenl=False)
    original.marker.append('modified after construction')
    payload = pickle.dumps(original)
    calls = PickleLexer.init_calls
    forget_tokens(monkeypatch, PickleLexer)

    restored = pickle.loads(payload)
    assert PickleLexer.init_calls == calls
    assert restored.marker == ['preserved', 'modified after construction']
    assert list(restored.get_tokens('abcde')) == \
        list(original.get_tokens('abcde'))


def test_pickle_slots(monkeypatch):
    original = SlottedPickleLexer(ensurenl=False)
    original.marker.append('modified slot')
    original.extra = 'instance dictionary'
    payload = pickle.dumps(original)
    forget_tokens(monkeypatch, SlottedPickleLexer)

    restored = pickle.loads(payload)
    assert restored.marker == ['preserved', 'modified slot']
    assert restored.extra == 'instance dictionary'
    assert list(restored.get_tokens('z')) == [(Text.Child, 'z')]


@pytest.mark.parametrize('warm', [False, True])
@pytest.mark.parametrize(('name', 'options', 'text'), [
    ('CSharpLexer', {'unicodelevel': 'full'}, 'var x = 1;\n'),
    ('NemerleLexer', {'unicodelevel': 'none'}, 'def x = 1;\n'),
    ('FortranLexer', {'backslash_escapes': True}, "print *, 'a\\n'\n"),
    ('Inform6TemplateLexer', {'i6t': '+i6t-inline'}, 'x {N} y\n'),
])
def test_pickle_a_variant_lexer(monkeypatch, name, options, text, warm):
    cls = getattr(lexers, name)
    original = cls(**options)
    expected = list(original.get_tokens(text))
    payload = pickle.dumps(original)
    if not warm:
        forget_tokens(monkeypatch, cls)

    restored = pickle.loads(payload)
    assert list(restored.get_tokens(text)) == expected
    assert restored.options == original.options
    if warm:
        # the table of the variant is the one of the class
        assert restored._tokens is original._tokens
