"""
    pygments.lexers.graphql
    ~~~~~~~~~~~~~~~~~~~~~~~

    Lexer for GraphQL, an open-source data query and manipulation
    language for APIs.

    More information:
    https://graphql.org/

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, words, include, bygroups, default
from pygments.token import (Comment, Keyword, Name, Number, Punctuation, String,
                            Whitespace)


__all__ = ["GraphQLLexer"]

OPERATION_TYPES = ("query", "mutation", "subscription")
BUILTIN_TYPES = ("Int", "Float", "String", "Boolean", "ID")
BOOLEAN_VALUES = ("true", "false", "null")
DIRECTIVE_LOCATIONS = (
    "QUERY",
    "MUTATION",
    "SUBSCRIPTION",
    "FIELD",
    "FRAGMENT_DEFINITION",
    "FRAGMENT_SPREAD",
    "INLINE_FRAGMENT",
    "VARIABLE_DEFINITION",
    "SCHEMA",
    "SCALAR",
    "OBJECT",
    "FIELD_DEFINITION",
    "ARGUMENT_DEFINITION",
    "INTERFACE",
    "UNION",
    "ENUM",
    "ENUM_VALUE",
    "INPUT_OBJECT",
    "INPUT_FIELD_DEFINITION",
)


class GraphQLLexer(RegexLexer):
    """
    Lexer for GraphQL syntax
    """
    name = "GraphQL"
    aliases = ["graphql"]
    filenames = ["*.graphql"]
    url = "https://graphql.org"
    version_added = '2.16'

    tokens = {
        "ignored_tokens": [
            (r"\s+", Whitespace),  # Whitespaces
            (r"#.*$", Comment),
            (",", Punctuation),  # Insignificant commas
        ],
        "value": [
            include("ignored_tokens"),
            (r"-?\d+(?![\d.eE])", Number.Integer, "#pop"),
            (
                r"-?\d+(\.\d+)?([eE][+-]?\d+)?",
                Number.Float,
                "#pop",
            ),
            (r'"""', String, ("#pop", "block_string")),
            (r'"', String, ("#pop", "string")),
            (words(BOOLEAN_VALUES, suffix=r"\b"), Name.Builtin, "#pop"),
            (r"\$[a-zA-Z_]\w*", Name.Variable, "#pop"),
            (r"[a-zA-Z_]\w*", Name.Constant, "#pop"),
            (r"\[", Punctuation, ("#pop", "list_value")),
            (r"\{", Punctuation, ("#pop", "object_value")),
        ],
        "list_value": [
            include("ignored_tokens"),
            ("]", Punctuation, "#pop"),
            default("value"),
        ],
        "object_value": [
            include("ignored_tokens"),
            (r"[a-zA-Z_]\w*", Name),
            (r":", Punctuation, "value"),
            (r"\}", Punctuation, "#pop"),
        ],
        "string": [
            (r'\\(["\\/bfnrt]|u[a-fA-F0-9]{4})', String.Escape),
            (r'[^\\"\n]+', String),  # all other characters
            (r'"', String, "#pop"),
        ],
        "block_string": [
            (r'\\"""', String.Escape),
            (r'"""', String, "#pop"),
            (r'[^\\"]+', String),
            (r'[\\"]', String),
        ],
        "root": [
            include("ignored_tokens"),
            include("description"),
            (words(OPERATION_TYPES, suffix=r"\b"), Keyword, "operation"),
            (r"\{", Punctuation, "selection_set"),
            (r"fragment\b", Keyword, "fragment_definition"),
            # Type system definitions
            (r"(extend|implements)\b", Keyword),
            (r"schema\b", Keyword, "schema_definition"),
            (r"scalar\b", Keyword, ("scalar_definition", "type_name")),
            (r"(type|interface|input)\b", Keyword, ("type_definition", "type_name")),
            (r"union\b", Keyword, ("union_definition", "type_name")),
            (r"enum\b", Keyword, ("enum_definition", "type_name")),
            (r"directive\b", Keyword, "directive_definition"),
        ],
        "operation": [
            include("ignored_tokens"),
            (r"[a-zA-Z_]\w*", Name.Function),
            (r"\(", Punctuation, "variable_definition"),
            (r"@[a-zA-Z_]\w*", Name.Decorator, "directive"),
            (r"\{", Punctuation, ("#pop", "selection_set")),
        ],
        "variable_definition": [
            include("ignored_tokens"),
            (r"\$[a-zA-Z_]\w*", Name.Variable),
            (r"[\]!]", Punctuation),
            (r":", Punctuation, "type"),
            (r"=", Punctuation, "value"),
            (r"@[a-zA-Z_]\w*", Name.Decorator, "directive"),
            (r"\)", Punctuation, "#pop"),
        ],
        "type": [
            include("ignored_tokens"),
            (r"\[", Punctuation),
            (words(BUILTIN_TYPES, suffix=r"\b"), Name.Builtin, "#pop"),
            (r"[a-zA-Z_]\w*", Name.Class.Ref, "#pop"),
        ],
        "selection_set": [
            include("ignored_tokens"),
            (r"([a-zA-Z_]\w*)(\s*)(:)", bygroups(Name.Label, Whitespace, Punctuation)),
            (r"[a-zA-Z_]\w*", Name),  # Field
            (
                r"(\.\.\.)(\s+)(on)\b",
                bygroups(Punctuation, Whitespace, Keyword),
                "inline_fragment",
            ),
            (r"\.\.\.", Punctuation, "fragment_spread"),
            (r"\(", Punctuation, "arguments"),
            (r"@[a-zA-Z_]\w*", Name.Decorator, "directive"),
            (r"\{", Punctuation, "selection_set"),
            (r"\}", Punctuation, "#pop"),
        ],
        "directive": [
            include("ignored_tokens"),
            (r"\(", Punctuation, ("#pop", "arguments")),
            # A directive without arguments ends where its name ends.
            default("#pop"),
        ],
        "arguments": [
            include("ignored_tokens"),
            (r"[a-zA-Z_]\w*", Name),
            (r":", Punctuation, "value"),
            (r"\)", Punctuation, "#pop"),
        ],
        # Fragments
        "fragment_definition": [
            include("ignored_tokens"),
            (r"[\]!]", Punctuation),  # For NamedType
            (r"on\b", Keyword, "type"),
            (r"[a-zA-Z_]\w*", Name.Function),
            (r"@[a-zA-Z_]\w*", Name.Decorator, "directive"),
            (r"\{", Punctuation, ("#pop", "selection_set")),
        ],
        "fragment_spread": [
            include("ignored_tokens"),
            (r"@[a-zA-Z_]\w*", Name.Decorator, "directive"),
            (r"[a-zA-Z_]\w*", Name, "#pop"),  # Fragment name
            # An inline fragment without a type condition, as in `... {`
            # or `... @include(if: $foo) {`.
            (r"\{", Punctuation, ("#pop", "selection_set")),
        ],
        "inline_fragment": [
            include("ignored_tokens"),
            (r"[a-zA-Z_]\w*", Name.Class.Ref),  # Type condition
            (r"@[a-zA-Z_]\w*", Name.Decorator, "directive"),
            (r"\{", Punctuation, ("#pop", "selection_set")),
        ],
        # Type system
        "description": [
            (r'"""', String, "block_string"),
            (r'"', String, "string"),
        ],
        "type_system_directives": [
            (
                r"(@[a-zA-Z_]\w*)(\s*)(\()",
                bygroups(Name.Decorator, Whitespace, Punctuation),
                "arguments",
            ),
            (r"@[a-zA-Z_]\w*", Name.Decorator),
        ],
        "type_name": [
            include("ignored_tokens"),
            (r"[a-zA-Z_]\w*", Name.Class, "#pop"),
            default("#pop"),
        ],
        "type_reference": [
            include("ignored_tokens"),
            (r"[a-zA-Z_]\w*", Name.Class.Ref, "#pop"),
            default("#pop"),
        ],
        "schema_definition": [
            include("ignored_tokens"),
            include("type_system_directives"),
            (r"\{", Punctuation, ("#pop", "operation_types")),
            default("#pop"),
        ],
        "operation_types": [
            include("ignored_tokens"),
            (words(OPERATION_TYPES, suffix=r"\b"), Keyword),
            (r":", Punctuation, "type"),
            (r"\}", Punctuation, "#pop"),
        ],
        "scalar_definition": [
            include("ignored_tokens"),
            include("type_system_directives"),
            default("#pop"),
        ],
        "type_definition": [
            include("ignored_tokens"),
            include("type_system_directives"),
            (r"implements\b", Keyword, "implemented_interface"),
            (r"&", Punctuation, "implemented_interface"),
            (r"\{", Punctuation, ("#pop", "fields_definition")),
            default("#pop"),
        ],
        "implemented_interface": [
            (r"&", Punctuation),  # Optional before the first interface
            include("type_reference"),
        ],
        "fields_definition": [
            include("ignored_tokens"),
            include("description"),
            include("type_system_directives"),
            (r"[a-zA-Z_]\w*", Name),
            (r"\(", Punctuation, "arguments_definition"),
            (r"[\]!]", Punctuation),
            (r":", Punctuation, "type"),
            (r"=", Punctuation, "value"),  # Default value of an input field
            (r"\}", Punctuation, "#pop"),
        ],
        "arguments_definition": [
            include("ignored_tokens"),
            include("description"),
            include("type_system_directives"),
            (r"[a-zA-Z_]\w*", Name),
            (r"[\]!]", Punctuation),
            (r":", Punctuation, "type"),
            (r"=", Punctuation, "value"),
            (r"\)", Punctuation, "#pop"),
        ],
        "union_definition": [
            include("ignored_tokens"),
            include("type_system_directives"),
            (r"[=|]", Punctuation, "union_member"),
            default("#pop"),
        ],
        "union_member": [
            (r"\|", Punctuation),  # Optional before the first member
            include("type_reference"),
        ],
        "enum_definition": [
            include("ignored_tokens"),
            include("type_system_directives"),
            (r"\{", Punctuation, ("#pop", "enum_values")),
            default("#pop"),
        ],
        "enum_values": [
            include("ignored_tokens"),
            include("description"),
            include("type_system_directives"),
            (r"[a-zA-Z_]\w*", Name.Constant),
            (r"\}", Punctuation, "#pop"),
        ],
        "directive_definition": [
            include("ignored_tokens"),
            (r"@[a-zA-Z_]\w*", Name.Decorator),
            (r"\(", Punctuation, "arguments_definition"),
            (r"repeatable\b", Keyword),
            (r"on\b", Keyword, ("#pop", "directive_locations")),
            default("#pop"),
        ],
        "directive_locations": [
            include("ignored_tokens"),
            (r"\|", Punctuation),
            (words(DIRECTIVE_LOCATIONS, suffix=r"\b"), Keyword),
            default("#pop"),
        ],
    }
