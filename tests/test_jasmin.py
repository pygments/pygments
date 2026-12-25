"""
    Jasmin Tests
    ~~~~~~~~~~~~

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexers.jvm import JasminLexer


def test_unclosed_descriptors_at_end():
    # Used to loop forever: text that ends within a method's descriptors.
    for text in ('invokeinterface a/b(', 'invokeinterface a/b(I'):
        tokens = list(JasminLexer().get_tokens_unprocessed(text))
        assert ''.join(value for _, _, value in tokens) == text
