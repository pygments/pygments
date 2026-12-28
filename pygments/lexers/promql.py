"""
    pygments.lexers.promql
    ~~~~~~~~~~~~~~~~~~~~~~

    Lexer for Prometheus Query Language.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

from pygments.lexer import RegexLexer, bygroups, default, include, words
from pygments.token import Comment, Keyword, Name, Number, Operator, \
    Punctuation, String, Whitespace

__all__ = ["PromQLLexer"]


class PromQLLexer(RegexLexer):
    """
    For PromQL queries.

    For details about the grammar see:
    https://github.com/prometheus/prometheus/tree/master/promql/parser
    """

    name = "PromQL"
    url = 'https://prometheus.io/docs/prometheus/latest/querying/basics/'
    aliases = ["promql"]
    filenames = ["*.promql"]
    version_added = '2.7'

    base_keywords = (
        words(
            (
                "bool",
                "by",
                "group_left",
                "group_right",
                "ignoring",
                "offset",
                "on",
                "without",
            ),
            suffix=r"\b(?!:)",
        ),
        Keyword,
    )

    aggregator_keywords = (
        words(
            (
                "sum",
                "min",
                "max",
                "avg",
                "group",
                "stddev",
                "stdvar",
                "count",
                "count_values",
                "bottomk",
                "topk",
                "quantile",
            ),
            suffix=r"\b(?!:)",
        ),
        Keyword,
    )

    function_keywords = (
        words(
            (
                "abs",
                "absent",
                "absent_over_time",
                "avg_over_time",
                "ceil",
                "changes",
                "clamp_max",
                "clamp_min",
                "count_over_time",
                "day_of_month",
                "day_of_week",
                "days_in_month",
                "delta",
                "deriv",
                "exp",
                "floor",
                "histogram_quantile",
                "holt_winters",
                "hour",
                "idelta",
                "increase",
                "irate",
                "label_join",
                "label_replace",
                "ln",
                "log10",
                "log2",
                "max_over_time",
                "min_over_time",
                "minute",
                "month",
                "predict_linear",
                "quantile_over_time",
                "rate",
                "resets",
                "round",
                "scalar",
                "sort",
                "sort_desc",
                "sqrt",
                "stddev_over_time",
                "stdvar_over_time",
                "sum_over_time",
                "time",
                "timestamp",
                "vector",
                "year",
            ),
            suffix=r"\b(?!:)",
        ),
        Keyword.Reserved,
    )

    _digits = r"[0-9]+(?:_[0-9]+)*"

    tokens = {
        "root": [
            (r"\n", Whitespace),
            (r"\s+", Whitespace),
            (r",", Punctuation),
            # Keywords
            base_keywords,
            aggregator_keywords,
            function_keywords,
            # Offsets
            (r"-?(?:[0-9]+(?:ms|[smhdwy]))+", String),
            # Numbers
            (r"-?0[xX][0-9a-fA-F]+(?:_[0-9a-fA-F]+)*", Number.Hex),
            (rf"-?(?:{_digits}\.(?:{_digits})?|\.{_digits})"
             rf"(?:[eE][+-]?{_digits})?", Number.Float),
            (rf"-?{_digits}[eE][+-]?{_digits}", Number.Float),
            (rf"-?{_digits}", Number.Integer),
            (r"(?i:inf|nan)\b(?!:)", Number.Float),
            # Comments
            (r"#[^\n]*$", Comment.Single),
            # Operators
            (r"[+\-*/%^@]", Operator),
            (r"==|!=|>=|<=|<|>", Operator),
            (r"(?:and|or|unless)\b(?!:)", Operator.Word),
            # Metrics; recording rules have colons in their names
            (r"[_a-zA-Z:][a-zA-Z0-9_:]*", Name.Variable),
            # Params
            include("strings"),
            # Other states
            (r"\(", Operator, "function"),
            (r"\)", Operator),
            (r"\{", Punctuation, "labels"),
            (r"\[", Punctuation, "range"),
        ],
        "labels": [
            (r"\}", Punctuation, "#pop"),
            (r"\n", Whitespace),
            (r"\s+", Whitespace),
            (r",", Punctuation),
            (r"#[^\n]*$", Comment.Single),
            (r"=~|!=|=|!~", Operator, "label-value"),
            (r"[_a-zA-Z][a-zA-Z0-9_]*", Name.Label),
            # Names with other characters are quoted: a label name before a
            # matcher, else the metric name (see label_matcher in
            # https://github.com/prometheus/prometheus/blob/main/promql/parser/generated_parser.y)
            (r'(")((?:[^"\\\n]|\\.)*)(")(?=\s*[=!])',
             bygroups(Punctuation, Name.Label, Punctuation)),
            (r"(')((?:[^'\\\n]|\\.)*)(')(?=\s*[=!])",
             bygroups(Punctuation, Name.Label, Punctuation)),
            (r"(`)([^`]*)(`)(?=\s*[=!])",
             bygroups(Punctuation, Name.Label, Punctuation)),
            (r'(")((?:[^"\\\n]|\\.?)*)("?)',
             bygroups(Punctuation, Name.Variable, Punctuation)),
            (r"(')((?:[^'\\\n]|\\.?)*)('?)",
             bygroups(Punctuation, Name.Variable, Punctuation)),
            (r"(`)([^`]*)(`?)",
             bygroups(Punctuation, Name.Variable, Punctuation)),
        ],
        "label-value": [
            (r"\s+", Whitespace),
            include("strings"),
            default("#pop"),
        ],
        "strings": [
            # a string without its closing quote ends with the line
            (r'(")((?:[^"\\\n]|\\.?)*)("?)',
             bygroups(Punctuation, String, Punctuation)),
            (r"(')((?:[^'\\\n]|\\.?)*)('?)",
             bygroups(Punctuation, String, Punctuation)),
            # a raw string has no escapes and can span lines
            (r"(`)([^`]*)(`?)",
             bygroups(Punctuation, String, Punctuation)),
        ],
        "range": [
            (r"\]", Punctuation, "#pop"),
            (r"\s+", Whitespace),
            (r":", Punctuation),
            (r"(?:[0-9]+(?:ms|[smhdwy]))+", String),
        ],
        "function": [
            (r"\)", Operator, "#pop"),
            (r"\(", Operator, "#push"),
            default("#pop"),
        ],
    }
