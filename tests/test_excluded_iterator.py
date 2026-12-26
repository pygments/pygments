from pygments.util import duplicates_removed


def test_excluded_iterator():
    excluded = iter(["a", "c"])
    assert duplicates_removed(["b", "a", "b", "c", "d"], excluded) == ["b", "d"]
