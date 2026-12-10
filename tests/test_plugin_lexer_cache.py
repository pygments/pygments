"""Plugin lexer lookup must reuse loaded classes without freezing discovery."""
import importlib.metadata
import sys
import types
from collections import Counter

import pytest

from pygments import plugin
from pygments.lexer import RegexLexer
from pygments.lexers import find_lexer_class, find_lexer_class_by_name, get_lexer_by_name
from pygments.token import Text
from pygments.util import ClassNotFound


@pytest.fixture(params=['legacy', 'selectable'])
def discovered_plugins(monkeypatch, request):
    class First(RegexLexer):
        name = 'Local cache fixture'
        aliases = ['local_cache_fixture']
        tokens = {'root': [(r'.+', Text)]}

    class Second(First):
        name = 'Second cache fixture'

    module = types.ModuleType('_pygments_local_cache_fixture')
    module.Target = First
    monkeypatch.setitem(sys.modules, module.__name__, module)
    entry = importlib.metadata.EntryPoint(
        name='local-cache-fixture', value=module.__name__ + ':Target',
        group=plugin.LEXER_ENTRY_POINT)
    entries = [entry]
    calls = Counter()
    original_load = importlib.metadata.EntryPoint.load

    def load(entrypoint):
        calls[entrypoint.name] += 1
        return original_load(entrypoint)

    monkeypatch.setattr(importlib.metadata.EntryPoint, 'load', load)
    # Return a new discovery collection on cache misses, as metadata does.
    class SelectableGroups:
        def select(self, *, group):
            return list(entries) if group == plugin.LEXER_ENTRY_POINT else []

    def discover():
        if request.param == 'selectable':
            return SelectableGroups()
        return {plugin.LEXER_ENTRY_POINT: list(entries)}

    monkeypatch.setattr(importlib.metadata, 'entry_points', discover)
    plugin.iter_entry_points.cache_clear()
    yield types.SimpleNamespace(first=First, second=Second, module=module,
                                entry=entry, entries=entries, calls=calls)
    plugin.iter_entry_points.cache_clear()


@pytest.mark.parametrize('lookup', [find_lexer_class_by_name, get_lexer_by_name])
def test_repeated_alias_lookup_loads_plugin_once(discovered_plugins, lookup):
    fixture = discovered_plugins
    for _ in range(4):
        result = lookup('local_cache_fixture')
        if lookup is find_lexer_class_by_name:
            assert result is fixture.first
        else:
            assert type(result) is fixture.first
    assert fixture.calls == {'local-cache-fixture': 1}


def test_named_class_lookup_loads_plugin_once(discovered_plugins):
    fixture = discovered_plugins
    assert find_lexer_class(fixture.first.name) is fixture.first
    assert find_lexer_class(fixture.first.name) is fixture.first
    assert fixture.calls == {'local-cache-fixture': 1}


def test_instances_and_options_are_not_cached(discovered_plugins):
    first = get_lexer_by_name('local_cache_fixture', ensurenl=False)
    second = get_lexer_by_name('local_cache_fixture', ensurenl=True)
    assert first is not second
    assert ''.join(v for _, v in first.get_tokens('example')) == 'example'
    assert ''.join(v for _, v in second.get_tokens('example')) == 'example\n'


def test_metadata_refresh_reloads_even_the_same_entrypoint(discovered_plugins):
    fixture = discovered_plugins
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.first
    fixture.module.Target = fixture.second
    plugin.iter_entry_points.cache_clear()
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.second
    assert fixture.calls == {'local-cache-fixture': 2}


def test_removed_plugin_stops_resolving_after_refresh(discovered_plugins):
    fixture = discovered_plugins
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.first
    fixture.entries.clear()
    plugin.iter_entry_points.cache_clear()
    with pytest.raises(ClassNotFound):
        find_lexer_class_by_name('local_cache_fixture')


def test_new_plugin_after_a_miss_is_discovered(discovered_plugins):
    fixture = discovered_plugins
    fixture.entries.clear()
    plugin.iter_entry_points.cache_clear()
    with pytest.raises(ClassNotFound):
        find_lexer_class_by_name('local_cache_fixture')
    fixture.entries.append(fixture.entry)
    plugin.iter_entry_points.cache_clear()
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.first


def test_builtin_alias_still_wins(discovered_plugins):
    fixture = discovered_plugins
    fixture.first.aliases.append('python')
    assert find_lexer_class_by_name('python') is not fixture.first
    assert not fixture.calls


def test_lookup_does_not_eagerly_import_later_plugins(discovered_plugins):
    fixture = discovered_plugins
    fixture.entries.append(importlib.metadata.EntryPoint(
        name='missing-later-plugin', value='_missing_local_plugin:Lexer',
        group=plugin.LEXER_ENTRY_POINT))
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.first
    assert fixture.calls == {'local-cache-fixture': 1}


def test_failed_plugin_import_can_be_retried(discovered_plugins):
    fixture = discovered_plugins
    del fixture.module.Target
    with pytest.raises(AttributeError):
        find_lexer_class_by_name('local_cache_fixture')
    fixture.module.Target = fixture.first
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.first
    assert fixture.calls == {'local-cache-fixture': 2}


def test_mutating_class_aliases_remains_visible(discovered_plugins):
    fixture = discovered_plugins
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.first
    fixture.first.aliases.append('another_local_cache_alias')
    assert find_lexer_class_by_name('another_local_cache_alias') is fixture.first
    assert fixture.calls == {'local-cache-fixture': 1}


def test_enumeration_reuses_classes_in_entrypoint_order(discovered_plugins):
    fixture = discovered_plugins
    fixture.module.Other = fixture.second
    fixture.entries.append(importlib.metadata.EntryPoint(
        name='second-local-cache-fixture',
        value=fixture.module.__name__ + ':Other', group=plugin.LEXER_ENTRY_POINT))
    assert list(plugin.find_plugin_lexers()) == [fixture.first, fixture.second]
    assert list(plugin.find_plugin_lexers()) == [fixture.first, fixture.second]
    assert fixture.calls == {
        'local-cache-fixture': 1, 'second-local-cache-fixture': 1}


def test_first_plugin_with_matching_alias_still_wins(discovered_plugins):
    fixture = discovered_plugins
    fixture.module.Other = fixture.second
    fixture.entries.append(importlib.metadata.EntryPoint(
        name='second-local-cache-fixture',
        value=fixture.module.__name__ + ':Other', group=plugin.LEXER_ENTRY_POINT))
    assert find_lexer_class_by_name('local_cache_fixture') is fixture.first
    assert fixture.calls == {'local-cache-fixture': 1}
