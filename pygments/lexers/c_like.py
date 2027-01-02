"""
    pygments.lexers.c_like
    ~~~~~~~~~~~~~~~~~~~~~~

    Lexers for other C-like languages.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

import re

from pygments.lexer import RegexLexer, include, bygroups, inherit, words, \
    default, using
from pygments.token import Text, Comment, Operator, Keyword, Name, String, \
    Number, Punctuation, Whitespace

from pygments.lexers.c_cpp import CLexer, CppLexer
from pygments.lexers import _mql_builtins

__all__ = ['PikeLexer', 'NesCLexer', 'ClayLexer', 'ECLexer', 'ValaLexer',
           'CudaLexer', 'SwigLexer', 'MqlLexer', 'ArduinoLexer', 'CharmciLexer',
           'OmgIdlLexer', 'PromelaLexer', 'FlexLexer', 'MetalLexer']


class PikeLexer(CppLexer):
    """
    For `Pike <http://pike.lysator.liu.se/>`_ source code.
    """
    name = 'Pike'
    aliases = ['pike']
    filenames = ['*.pike', '*.pmod']
    mimetypes = ['text/x-pike']
    version_added = '2.0'

    tokens = {
        'statements': [
            (r'case\b', Keyword, 'case-value'),
            (words((
                'catch', 'new', 'private', 'protected', 'public', 'gauge',
                'throw', 'throws', 'class', 'interface', 'implement', 'abstract',
                'extends', 'from', 'this', 'super', 'constant', 'final', 'static',
                'import', 'use', 'extern', 'inline', 'proto', 'break', 'continue',
                'if', 'else', 'for', 'while', 'do', 'switch', 'case', 'as', 'in',
                'version', 'return', 'true', 'false', 'null',
                '__VERSION__', '__MAJOR__', '__MINOR__', '__BUILD__', '__REAL_VERSION__',
                '__REAL_MAJOR__', '__REAL_MINOR__', '__REAL_BUILD__', '__DATE__', '__TIME__',
                '__FILE__', '__DIR__', '__LINE__', '__AUTO_BIGNUM__', '__NT__', '__PIKE__',
                '__amigaos__', '_Pragma', 'static_assert', 'defined', 'sscanf'), suffix=r'\b'),
             Keyword),
            (r'(bool|int|long|float|short|double|char|string|object|void|mapping|'
             r'array|multiset|program|function|lambda|mixed|'
             r'[a-z_][a-z0-9_]*_t)\b',
             Keyword.Type),
            (r'(class)(\s+)', bygroups(Keyword, Whitespace), 'classname'),
            (r'[~!%^&*+=|?:<>/@-]', Operator),
            inherit,
        ],
        'classname': [
            (r'[a-zA-Z_]\w*', Name.Class, '#pop'),
            # template specification
            (r'\s*(?=>)', Whitespace, '#pop'),
        ],
    }


class NesCLexer(CLexer):
    """
    For `nesC <https://github.com/tinyos/nesc>`_ source code with preprocessor
    directives.
    """
    name = 'nesC'
    aliases = ['nesc']
    filenames = ['*.nc']
    mimetypes = ['text/x-nescsrc']
    version_added = '2.0'

    tokens = {
        'statements': [
            (words((
                'abstract', 'as', 'async', 'atomic', 'call', 'command', 'component',
                'components', 'configuration', 'event', 'extends', 'generic',
                'implementation', 'includes', 'interface', 'module', 'new', 'norace',
                'post', 'provides', 'signal', 'task', 'uses'), suffix=r'\b'),
             Keyword),
            (words(('nx_struct', 'nx_union', 'nx_int8_t', 'nx_int16_t', 'nx_int32_t',
                    'nx_int64_t', 'nx_uint8_t', 'nx_uint16_t', 'nx_uint32_t',
                    'nx_uint64_t'), suffix=r'\b'),
             Keyword.Type),
            inherit,
        ],
    }


class ClayLexer(RegexLexer):
    """
    For Clay source.
    """
    name = 'Clay'
    filenames = ['*.clay']
    aliases = ['clay']
    mimetypes = ['text/x-clay']
    url = 'http://claylabs.com/clay'
    version_added = '2.0'

    tokens = {
        'root': [
            (r'\s+', Whitespace),
            (r'//[^\n]*$', Comment.Single),
            (r'/(\\\n)?[*][\s\S]*?(?:[*](\\\n)?/|\Z)', Comment.Multiline),
            (words(('public', 'private', 'import', 'as', 'record', 'variant',
                    'instance', 'define', 'overload', 'default',
                    'external', 'alias', 'rvalue', 'ref',
                    'forward', 'inline', 'noinline',
                    'forceinline', 'enum', 'var', 'and', 'or',
                    'not', 'if', 'else', 'goto', 'return',
                    'while', 'switch', 'case', 'break',
                    'continue', 'for', 'in', 'true', 'false',
                    'try', 'catch', 'throw', 'finally',
                    'onerror', 'staticassert', 'eval', 'when',
                    'newtype', '__FILE__', '__LINE__',
                    '__COLUMN__', '__ARG__'), prefix=r'\b', suffix=r'\b'), Keyword),
            (r'[~!%^&*+=|:<>/-]', Operator),
            (r'[#(){}\[\],;.]', Punctuation),
            (r'0x[0-9a-fA-F]+[LlUu]*', Number.Hex),
            (r'\d+[LlUu]*', Number.Integer),
            (r'\b(true|false)\b', Name.Builtin),
            (r'(?i)[a-z_?][\w?]*', Name),
            (r'"""', String, 'tdqs'),
            (r'"', String, 'dqs'),
        ],
        'strings': [
            (r'(?i)\\(x[0-9a-f]{2}|.)', String.Escape),
            (r'[^\\"]+', String),
        ],
        'nl': [
            (r'\n', String),
        ],
        'dqs': [
            (r'"', String, '#pop'),
            include('strings'),
        ],
        'tdqs': [
            (r'"""', String, '#pop'),
            include('strings'),
            include('nl'),
        ],
    }


class ECLexer(CLexer):
    """
    For eC source code with preprocessor directives.
    """
    name = 'eC'
    aliases = ['ec']
    filenames = ['*.ec', '*.eh']
    mimetypes = ['text/x-echdr', 'text/x-ecsrc']
    url = 'https://ec-lang.org'
    version_added = '1.5'

    tokens = {
        'statements': [
            (words((
                'virtual', 'class', 'private', 'public', 'property', 'import',
                'delete', 'new', 'new0', 'renew', 'renew0', 'define', 'get',
                'set', 'remote', 'dllexport', 'dllimport', 'stdcall', 'subclass',
                '__on_register_module', 'namespace', 'using', 'typed_object',
                'any_object', 'incref', 'register', 'watch', 'stopwatching', 'firewatchers',
                'watchable', 'class_designer', 'class_fixed', 'class_no_expansion', 'isset',
                'class_default_property', 'property_category', 'class_data',
                'class_property', 'thisclass', 'dbtable', 'dbindex',
                'database_open', 'dbfield'), suffix=r'\b'), Keyword),
            (words(('uint', 'uint16', 'uint32', 'uint64', 'bool', 'byte',
                    'unichar', 'int64'), suffix=r'\b'),
             Keyword.Type),
            (r'(class)(\s+)', bygroups(Keyword, Whitespace), 'classname'),
            (r'(null|value|this)\b', Name.Builtin),
            inherit,
        ]
    }


class ValaLexer(RegexLexer):
    """
    For Vala source code with preprocessor directives.
    """
    name = 'Vala'
    aliases = ['vala', 'vapi']
    filenames = ['*.vala', '*.vapi']
    mimetypes = ['text/x-vala']
    url = 'https://vala.dev'
    version_added = '1.1'

    tokens = {
        'whitespace': [
            (r'^\s*#if\s+0', Comment.Preproc, 'if0'),
            (r'^\s*#(?:if|elif|else|endif)\b[^\n]*', Comment.Preproc),
            (r'\n', Whitespace),
            (r'\s+', Whitespace),
            (r'\\\n', Text),  # line continuation
            (r'//(\n|[\s\S]*?[^\\]\n)', Comment.Single),
            (r'/(\\\n)?[*][\s\S]*?(?:[*](\\\n)?/|\Z)', Comment.Multiline),
        ],
        'statements': [
            (r'(?s)""".*?"""', String),  # verbatim strings
            (r'[L@]?"', String, 'string'),
            (r"L?'(\\.|\\[0-7]{1,3}|\\x[a-fA-F0-9]{1,2}|[^\\\'\n])'",
             String.Char),
            (r'(\d+\.\d*|\.\d+|\d+)[eE][+-]?\d+[lL]?', Number.Float),
            (r'(\d+\.\d*|\.\d+|\d+[fF])[fF]?', Number.Float),
            (r'0x[0-9a-fA-F]+[Ll]?', Number.Hex),
            (r'0[0-7]+[Ll]?', Number.Oct),
            (r'\d+[Ll]?', Number.Integer),
            # A slash after a postfix increment or decrement means division.
            (r'\+\+|--', Operator),
            (r'\?\?|&&|\|\||[!=<>+-]', Operator, 'possible-regex'),
            (r'[~%^&*|?:/]', Operator),
            (r'(\[)(Compact|Immutable|(?:Boolean|Simple)Type)(\])',
             bygroups(Punctuation, Name.Decorator, Punctuation)),
            # TODO: "correctly" parse complex code attributes
            (r'(\[)(CCode|(?:Integer|Floating)Type)',
             bygroups(Punctuation, Name.Decorator)),
            (r'[(,{]', Punctuation, 'possible-regex'),
            (r'[)\[\].]', Punctuation),
            (r'return\b', Keyword, 'possible-regex'),
            (words((
                'as', 'base', 'break', 'case', 'catch', 'construct', 'continue',
                'default', 'delete', 'do', 'else', 'enum', 'finally', 'for',
                'foreach', 'get', 'if', 'in', 'is', 'lock', 'new', 'out', 'params',
                'set', 'sizeof', 'switch', 'this', 'throw', 'try',
                'typeof', 'while', 'yield'), suffix=r'\b'),
             Keyword),
            (words((
                'abstract', 'const', 'delegate', 'dynamic', 'ensures', 'extern',
                'inline', 'internal', 'override', 'owned', 'private', 'protected',
                'public', 'ref', 'requires', 'signal', 'static', 'throws', 'unowned',
                'var', 'virtual', 'volatile', 'weak', 'yields'), suffix=r'\b'),
             Keyword.Declaration),
            (r'(namespace|using)(\s+)', bygroups(Keyword.Namespace, Whitespace),
             'namespace'),
            (r'(class|errordomain|interface|struct)(\s+)',
             bygroups(Keyword.Declaration, Whitespace), 'class'),
            (r'(\.)([a-zA-Z_]\w*)',
             bygroups(Operator, Name.Attribute)),
            # void is an actual keyword, others are in glib-2.0.vapi
            (words((
                'void', 'bool', 'char', 'double', 'float', 'int', 'int8', 'int16',
                'int32', 'int64', 'long', 'short', 'size_t', 'ssize_t', 'string',
                'time_t', 'uchar', 'uint', 'uint8', 'uint16', 'uint32', 'uint64',
                'ulong', 'unichar', 'ushort'), suffix=r'\b'),
             Keyword.Type),
            (r'(true|false|null)\b', Name.Builtin),
            (r'@?[a-zA-Z_]\w*', Name),
        ],
        'root': [
            include('whitespace'),
            default('statement'),
        ],
        'statement': [
            include('whitespace'),
            include('statements'),
            (r'\}', Punctuation),
            (';', Punctuation, '#pop'),
        ],
        'possible-regex': [
            include('whitespace'),
            (r'/(?:[^/\\\n]|\\.)+/[ismxo]*', String.Regex, '#pop'),
            default('#pop'),
        ],
        'string': [
            (r'"', String, '#pop'),
            (r'\\([\\abfnrtv"\']|x[a-fA-F0-9]{2,4}|[0-7]{1,3})', String.Escape),
            (r'[^\\"\n]+', String),  # all other characters
            (r'\\\n', String),  # line continuation
            (r'\\', String),  # stray backslash
        ],
        'if0': [
            (r'^\s*#if.*?(?<!\\)\n', Comment.Preproc, '#push'),
            (r'^\s*#el(?:se|if).*\n', Comment.Preproc, '#pop'),
            (r'^\s*#endif.*?(?<!\\)\n', Comment.Preproc, '#pop'),
            (r'[^\n]*\n', Comment),
        ],
        'class': [
            (r'[a-zA-Z_]\w*', Name.Class, '#pop')
        ],
        'namespace': [
            (r'[a-zA-Z_][\w.]*', Name.Namespace, '#pop')
        ],
    }


class CudaLexer(CppLexer):
    """
    For NVIDIA CUDA™ source.
    """
    name = 'CUDA'
    filenames = ['*.cu', '*.cuh']
    aliases = ['cuda', 'cu']
    mimetypes = ['text/x-cuda']
    url = 'https://developer.nvidia.com/category/zone/cuda-zone'
    version_added = '1.6'

    function_qualifiers = {'__device__', '__global__', '__host__',
                           '__noinline__', '__forceinline__'}
    variable_qualifiers = {'__device__', '__constant__', '__shared__',
                           '__restrict__'}
    vector_types = {'char1', 'uchar1', 'char2', 'uchar2', 'char3', 'uchar3',
                    'char4', 'uchar4', 'short1', 'ushort1', 'short2', 'ushort2',
                    'short3', 'ushort3', 'short4', 'ushort4', 'int1', 'uint1',
                    'int2', 'uint2', 'int3', 'uint3', 'int4', 'uint4', 'long1',
                    'ulong1', 'long2', 'ulong2', 'long3', 'ulong3', 'long4',
                    'ulong4', 'longlong1', 'ulonglong1', 'longlong2',
                    'ulonglong2', 'float1', 'float2', 'float3', 'float4',
                    'double1', 'double2', 'dim3'}
    variables = {'gridDim', 'blockIdx', 'blockDim', 'threadIdx', 'warpSize'}
    functions = {'__threadfence_block', '__threadfence', '__threadfence_system',
                 '__syncthreads', '__syncthreads_count', '__syncthreads_and',
                 '__syncthreads_or'}
    execution_confs = {'<<<', '>>>'}

    def get_tokens_unprocessed(self, text, stack=('root',)):
        for index, token, value in CppLexer.get_tokens_unprocessed(self, text, stack):
            if token is Name:
                if value in self.variable_qualifiers:
                    token = Keyword.Type
                elif value in self.vector_types:
                    token = Keyword.Type
                elif value in self.variables:
                    token = Name.Builtin
                elif value in self.execution_confs:
                    token = Keyword.Pseudo
                elif value in self.function_qualifiers:
                    token = Keyword.Reserved
                elif value in self.functions:
                    token = Name.Builtin
            yield index, token, value


class MetalLexer(CppLexer):
    """
    For Metal Shading Language (MSL) source.

    MSL is based on C++14 (MSL 3.x) and C++17 (MSL 4.x); this lexer extends
    the C++ lexer with Metal function qualifiers, address spaces, built-in
    types and ``[[attribute]]`` names.
    """
    name = 'Metal'
    url = 'https://developer.apple.com/metal/'
    aliases = ['metal', 'msl']
    filenames = ['*.metal']
    mimetypes = ['text/x-metal']
    version_added = '2.22'

    function_qualifiers = {'kernel', 'vertex', 'fragment'}
    address_spaces = {'device', 'constant', 'thread', 'threadgroup',
                      'threadgroup_imageblock', 'ray_data', 'object_data'}
    scalar_types = {'bool', 'char', 'uchar', 'short', 'ushort', 'int', 'uint',
                    'long', 'ulong', 'half', 'float', 'bfloat', 'size_t',
                    'ptrdiff_t'}
    # Vectors of every scalar type and packed vectors of all but bool (the
    # packed_boolN names are reserved); the short matrix aliases (halfCxR,
    # floatCxR) exist only for half and float.
    vector_types = {
        prefix + t + n
        for t in ('bool', 'char', 'uchar', 'short', 'ushort', 'int', 'uint',
                  'long', 'ulong', 'half', 'float', 'bfloat')
        for n in '234'
        for prefix in ('', 'packed_')
        if not (prefix and t == 'bool')
    } | {
        f'{t}{c}x{r}' for t in ('half', 'float') for c in '234' for r in '234'
    }
    resource_types = {
        'texture1d', 'texture1d_array', 'texture2d', 'texture2d_array',
        'texture3d', 'texturecube', 'texturecube_array', 'texture2d_ms',
        'texture2d_ms_array', 'texture_buffer', 'depth2d', 'depth2d_array',
        'depthcube', 'depthcube_array', 'depth2d_ms', 'depth2d_ms_array',
        'sampler', 'imageblock', 'acceleration_structure',
        'instance_acceleration_structure', 'primitive_acceleration_structure',
        'intersection_function_table', 'visible_function_table', 'intersector',
        'intersection_query', 'intersection_result', 'intersection_result_ref',
        'ray', 'mesh', 'mesh_grid_properties',
        'patch_control_point', 'render_pipeline_state',
        'compute_pipeline_state', 'command_buffer', 'atomic', 'atomic_int',
        'atomic_uint', 'atomic_bool', 'atomic_float', 'atomic_ulong',
        'simdgroup_matrix', 'simdgroup_half8x8', 'simdgroup_float8x8',
        'simdgroup_bfloat8x8',
        'tensor', 'tensor_inline', 'tensor_handle', 'tensor_offset',
        'tensor_blockwise', 'tensor_plane_data', 'tensor_plane_scales',
        'cooperative_tensor', 'extents', 'dextents',
    }

    _dec = r"[0-9](?:'?[0-9])*"
    _hex = r"[0-9a-fA-F](?:'?[0-9a-fA-F])*"

    tokens = {
        'root': [
            # Consume the qualifier so the inherited function rule still
            # recognizes "type name(" and yields Name.Function.
            (r'(kernel|vertex|fragment)(\s+|(?=/[*/]))',
             bygroups(Keyword.Reserved, Whitespace)),
            inherit,
        ],
        'statements': [
            # Half-precision literals need a '.', an exponent or both
            # ("2h" is not valid MSL): 0x1.8p1h, 1.0h, 2.H, .5h, 1e-3h.
            # The optional sign mirrors CppLexer's float rules.
            (r'-?0[xX](?:' + _hex + r'(?:\.(?:' + _hex + r')?)?|\.' + _hex +
             r')[pP][+-]?' + _dec + r'[hH]\b', Number.Float),
            (r'-?(?:(?:' + _dec + r'\.(?:' + _dec + r')?|\.' + _dec +
             r')(?:[eE][+-]?' + _dec + r')?|' + _dec + r'[eE][+-]?' + _dec +
             r')[hH]\b', Number.Float),
            inherit,
        ],
    }

    def get_tokens_unprocessed(self, text, stack=('root',)):
        # CppLexer emits '[[' / ']]' as single tokens when it recognizes an
        # attribute, but falls back to separate brackets in some contexts,
        # notably '[[buffer(0)]]' inside a parameter list.  In C++ two
        # consecutive '[' can only start an attribute, so track brackets
        # here and give names in attribute-name position (right after the
        # opening brackets, a top-level ',' or '::') the same Name.Attribute
        # token CppLexer uses.
        #
        # Stack entries: 'a' attribute, 'i' subscript, '(' parenthesis or
        # '{' braced initializer opened inside one of them.  Only the top is
        # ever inspected.
        brackets = []
        prev = prev2 = prev3 = None  # previous significant token values
        half_closed = False    # first ']' of a separate ']' ']' pair seen
        # For each open '(' the two significant values before it, and the
        # same pair for the last ')' seen, to tell a trailing return type
        # ('auto f() -> half', '[]() -> half') from member access
        # ('get(p)->mesh').
        parens = []
        closed_paren = None

        def close_bracket():
            nonlocal half_closed
            if brackets and brackets[-1] == 'i':
                brackets.pop()
            elif brackets and brackets[-1] == 'a':
                if half_closed:
                    brackets.pop()
                    half_closed = False
                    return
                half_closed = True
                return
            half_closed = False

        for index, token, value in CppLexer.get_tokens_unprocessed(
                self, text, stack):
            if token in Text or token in Comment:
                yield index, token, value
                continue
            if (brackets and brackets[-1] == 'a' and prev == ')'
                    and (token is Name or token in Keyword)):
                # A name cannot follow a complete attribute argument list:
                # the attribute was left unclosed.
                brackets.pop()
                half_closed = False
            attribute_name = (brackets and brackets[-1] == 'a'
                              and prev in ('[[', '[', ',', ':'))
            arrow = prev == '>' and prev2 == '-'
            member = prev == '.' or (
                arrow and not self._is_trailing_return(prev3, closed_paren))
            if token is Punctuation and value == '(':
                parens.append((prev2, prev))
            elif token is Punctuation and value == ')':
                closed_paren = parens.pop() if parens else None
            if token is Punctuation:
                if value == '[[':
                    brackets.append('a')
                    half_closed = False
                elif value == '[':
                    if prev == '[' and brackets and brackets[-1] == 'i':
                        brackets[-1] = 'a'
                    else:
                        brackets.append('i')
                    half_closed = False
                elif value == ']]':
                    if brackets and brackets[-1] == 'a':
                        brackets.pop()
                        half_closed = False
                    else:
                        close_bracket()
                        close_bracket()
                elif value == ']':
                    close_bracket()
                elif value == '(' and brackets:
                    brackets.append('(')
                    half_closed = False
                elif value == ')' and brackets:
                    if brackets[-1] == '(':
                        brackets.pop()
                    else:
                        brackets.clear()   # unbalanced: recover
                    half_closed = False
                elif value == '{' and brackets and brackets[-1] in '(i{':
                    # Braced initializer inside an argument or subscript,
                    # e.g. [[buffer(int{0})]].
                    brackets.append('{')
                    half_closed = False
                elif value == '}' and brackets and brackets[-1] == '{':
                    brackets.pop()
                    half_closed = False
                elif value in (';', '{', '}'):
                    # Statement or block boundary: recover from unclosed
                    # attributes.
                    brackets.clear()
                    half_closed = False
                else:
                    half_closed = False
            else:
                half_closed = False
            prev3, prev2, prev = prev2, prev, value
            if token is Name:
                if attribute_name:
                    token = Name.Attribute
                elif member:
                    pass
                elif value in self.address_spaces:
                    token = Keyword.Type
                elif value in self.function_qualifiers:
                    token = Keyword.Reserved
                elif (value in self.scalar_types or value in self.vector_types
                      or value in self.resource_types):
                    token = Keyword.Type
            elif token is Keyword.Reserved and value == 'thread':
                # CppLexer reserves 'thread' (MSVC __declspec(thread)); in
                # MSL it is an address space like the others.
                token = Keyword.Type
            yield index, token, value

    @staticmethod
    def _is_trailing_return(before_arrow, closed_paren):
        """Whether a '->' preceded by `before_arrow` starts a return type."""
        if before_arrow in ('const', 'volatile', 'mutable', 'noexcept', '&'):
            return True    # auto f() const -> T, []() mutable -> T
        if before_arrow != ')' or closed_paren is None:
            return False
        # The ')' closes the parameters of 'auto name(...)', of a lambda
        # '[...](...)' or a 'noexcept(...)' specifier.
        before_name, before_paren = closed_paren
        return (before_name == 'auto' or before_paren == ']'
                or before_paren == 'noexcept')


class SwigLexer(CppLexer):
    """
    For `SWIG <http://www.swig.org/>`_ source code.
    """
    name = 'SWIG'
    aliases = ['swig']
    filenames = ['*.swg', '*.i']
    mimetypes = ['text/swig']
    version_added = '2.0'
    priority = 0.04  # Lower than C/C++ and Objective C/C++

    tokens = {
        'root': [
            # Match it here so it won't be matched as a function in the rest of root
            (r'\$\**&?\w+', Name),
            inherit
        ],
        'statements': [
            # SWIG directives
            (r'%[a-z_][a-z0-9_]*', Keyword),
            # Special variables
            (r'\$\**&?\w+', Name),
            # Stringification / additional preprocessor directives
            (r'##*[a-zA-Z_]\w*', Comment.Preproc),
            inherit,
        ],
    }

    # This is a far from complete set of SWIG directives
    swig_directives = {
        # Most common directives
        '%apply', '%define', '%director', '%enddef', '%exception', '%extend',
        '%feature', '%fragment', '%ignore', '%immutable', '%import', '%include',
        '%inline', '%insert', '%module', '%newobject', '%nspace', '%pragma',
        '%rename', '%shared_ptr', '%template', '%typecheck', '%typemap',
        # Less common directives
        '%arg', '%attribute', '%bang', '%begin', '%callback', '%catches', '%clear',
        '%constant', '%copyctor', '%csconst', '%csconstvalue', '%csenum',
        '%csmethodmodifiers', '%csnothrowexception', '%default', '%defaultctor',
        '%defaultdtor', '%defined', '%delete', '%delobject', '%descriptor',
        '%exceptionclass', '%exceptionvar', '%extend_smart_pointer', '%fragments',
        '%header', '%ifcplusplus', '%ignorewarn', '%implicit', '%implicitconv',
        '%init', '%javaconst', '%javaconstvalue', '%javaenum', '%javaexception',
        '%javamethodmodifiers', '%kwargs', '%luacode', '%mutable', '%naturalvar',
        '%nestedworkaround', '%perlcode', '%pythonabc', '%pythonappend',
        '%pythoncallback', '%pythoncode', '%pythondynamic', '%pythonmaybecall',
        '%pythonnondynamic', '%pythonprepend', '%refobject', '%shadow', '%sizeof',
        '%trackobjects', '%types', '%unrefobject', '%varargs', '%warn',
        '%warnfilter'}

    def analyse_text(text):
        rv = 0
        # Search for SWIG directives, which are conventionally at the beginning of
        # a line. The probability of them being within a line is low, so let another
        # lexer win in this case.
        matches = re.findall(r'^[^\S\n]*(%[a-z_][a-z0-9_]*)', text, re.M)
        for m in matches:
            if m in SwigLexer.swig_directives:
                rv = 0.98
                break
            else:
                rv = 0.91  # Fraction higher than MatlabLexer
        return rv


class MqlLexer(CppLexer):
    """
    For `MQL4 <http://docs.mql4.com/>`_ and
    `MQL5 <http://www.mql5.com/en/docs>`_ source code.
    """
    name = 'MQL'
    aliases = ['mql', 'mq4', 'mq5', 'mql4', 'mql5']
    filenames = ['*.mq4', '*.mq5', '*.mqh']
    mimetypes = ['text/x-mql']
    version_added = '2.0'

    tokens = {
        'statements': [
            (words(_mql_builtins.keywords, suffix=r'\b'), Keyword),
            (words(_mql_builtins.c_types, suffix=r'\b'), Keyword.Type),
            (words(_mql_builtins.types, suffix=r'\b'), Keyword.Type),
            (words(_mql_builtins.constants, suffix=r'\b'), Name.Constant),
            (words(_mql_builtins.colors, prefix='(clr)?', suffix=r'\b'),
             Name.Constant),
            inherit,
        ],
    }


class ArduinoLexer(CppLexer):
    """
    For `Arduino(tm) <https://arduino.cc/>`_ source.

    This is an extension of the CppLexer, as the Arduino® Language is a superset
    of C++
    """

    name = 'Arduino'
    aliases = ['arduino']
    filenames = ['*.ino']
    mimetypes = ['text/x-arduino']
    version_added = '2.1'

    # Language sketch main structure functions
    structure = {'setup', 'loop'}

    # Language operators
    operators = {'not', 'or', 'and', 'xor'}

    # Language 'variables'
    variables = {
        'DIGITAL_MESSAGE', 'FIRMATA_STRING', 'ANALOG_MESSAGE', 'REPORT_DIGITAL',
        'REPORT_ANALOG', 'INPUT_PULLUP', 'SET_PIN_MODE', 'INTERNAL2V56', 'SYSTEM_RESET',
        'LED_BUILTIN', 'INTERNAL1V1', 'SYSEX_START', 'INTERNAL', 'EXTERNAL', 'HIGH',
        'LOW', 'INPUT', 'OUTPUT', 'true', 'false',
        'void', 'boolean', 'char', 'unsigned char', 'byte', 'int', 'unsigned int',
        'word', 'long', 'unsigned long', 'short', 'float', 'double', 'string', 'String',
        'array', 'static', 'volatile', 'const', 'private', 'virtual', 'operator',
        'sizeof', 'uint8_t', 'uint16_t', 'uint32_t', 'uint64_t', 'int8_t', 'int16_t',
        'int32_t', 'int64_t', 'dynamic_cast', 'typedef', 'const_cast', 'struct',
        'static_cast', 'union', 'unsigned', 'protected', 'bool', 'public', 'friend',
        'auto', 'enum', 'extern', 'class', 'reinterpret_cast', 'register', 'explicit',
        'signed', 'inline', 'delete', '_Bool', 'complex', '_Complex', '_Imaginary',
        'atomic_bool', 'atomic_char', 'atomic_schar', 'atomic_uchar', 'atomic_short',
        'atomic_ushort', 'atomic_int', 'atomic_uint', 'atomic_long', 'atomic_ulong',
        'atomic_llong', 'atomic_ullong', 'PROGMEM'}

    # Language shipped functions and class ( )
    functions = {
        'KeyboardController', 'MouseController', 'SoftwareSerial', 'EthernetServer',
        'EthernetClient', 'LiquidCrystal', 'RobotControl', 'GSMVoiceCall',
        'EthernetUDP', 'EsploraTFT', 'HttpClient', 'RobotMotor', 'WiFiClient',
        'GSMScanner', 'FileSystem', 'Scheduler', 'GSMServer', 'YunClient', 'YunServer',
        'IPAddress', 'GSMClient', 'GSMModem', 'Keyboard', 'Ethernet', 'Console',
        'GSMBand', 'Esplora', 'Stepper', 'Process', 'WiFiUDP', 'GSM_SMS', 'Mailbox',
        'USBHost', 'Firmata', 'PImage', 'Client', 'Server', 'GSMPIN', 'FileIO',
        'Bridge', 'Serial', 'EEPROM', 'Stream', 'Mouse', 'Audio', 'Servo', 'File',
        'Task', 'GPRS', 'WiFi', 'Wire', 'TFT', 'GSM', 'SPI', 'SD',
        'runShellCommandAsynchronously', 'analogWriteResolution',
        'retrieveCallingNumber', 'printFirmwareVersion', 'analogReadResolution',
        'sendDigitalPortPair', 'noListenOnLocalhost', 'readJoystickButton',
        'setFirmwareVersion', 'readJoystickSwitch', 'scrollDisplayRight',
        'getVoiceCallStatus', 'scrollDisplayLeft', 'writeMicroseconds',
        'delayMicroseconds', 'beginTransmission', 'getSignalStrength',
        'runAsynchronously', 'getAsynchronously', 'listenOnLocalhost',
        'getCurrentCarrier', 'readAccelerometer', 'messageAvailable',
        'sendDigitalPorts', 'lineFollowConfig', 'countryNameWrite', 'runShellCommand',
        'readStringUntil', 'rewindDirectory', 'readTemperature', 'setClockDivider',
        'readLightSensor', 'endTransmission', 'analogReference', 'detachInterrupt',
        'countryNameRead', 'attachInterrupt', 'encryptionType', 'readBytesUntil',
        'robotNameWrite', 'readMicrophone', 'robotNameRead', 'cityNameWrite',
        'userNameWrite', 'readJoystickY', 'readJoystickX', 'mouseReleased',
        'openNextFile', 'scanNetworks', 'noInterrupts', 'digitalWrite', 'beginSpeaker',
        'mousePressed', 'isActionDone', 'mouseDragged', 'displayLogos', 'noAutoscroll',
        'addParameter', 'remoteNumber', 'getModifiers', 'keyboardRead', 'userNameRead',
        'waitContinue', 'processInput', 'parseCommand', 'printVersion', 'readNetworks',
        'writeMessage', 'blinkVersion', 'cityNameRead', 'readMessage', 'setDataMode',
        'parsePacket', 'isListening', 'setBitOrder', 'beginPacket', 'isDirectory',
        'motorsWrite', 'drawCompass', 'digitalRead', 'clearScreen', 'serialEvent',
        'rightToLeft', 'setTextSize', 'leftToRight', 'requestFrom', 'keyReleased',
        'compassRead', 'analogWrite', 'interrupts', 'WiFiServer', 'disconnect',
        'playMelody', 'parseFloat', 'autoscroll', 'getPINUsed', 'setPINUsed',
        'setTimeout', 'sendAnalog', 'readSlider', 'analogRead', 'beginWrite',
        'createChar', 'motorsStop', 'keyPressed', 'tempoWrite', 'readButton',
        'subnetMask', 'debugPrint', 'macAddress', 'writeGreen', 'randomSeed',
        'attachGPRS', 'readString', 'sendString', 'remotePort', 'releaseAll',
        'mouseMoved', 'background', 'getXChange', 'getYChange', 'answerCall',
        'getResult', 'voiceCall', 'endPacket', 'constrain', 'getSocket', 'writeJSON',
        'getButton', 'available', 'connected', 'findUntil', 'readBytes', 'exitValue',
        'readGreen', 'writeBlue', 'startLoop', 'isPressed', 'sendSysex',
        'pauseMode', 'gatewayIP', 'setCursor', 'getOemKey', 'tuneWrite', 'noDisplay',
        'loadImage', 'switchPIN', 'onRequest', 'onReceive', 'changePIN', 'playFile',
        'noBuffer', 'parseInt', 'overflow', 'checkPIN', 'knobRead', 'beginTFT',
        'bitClear', 'updateIR', 'bitWrite', 'position', 'writeRGB', 'highByte',
        'writeRed', 'setSpeed', 'readBlue', 'noStroke', 'remoteIP', 'transfer',
        'shutdown', 'hangCall', 'beginSMS', 'endWrite', 'attached', 'maintain',
        'noCursor', 'checkReg', 'checkPUK', 'shiftOut', 'isValid', 'shiftIn', 'pulseIn',
        'connect', 'println', 'localIP', 'pinMode', 'getIMEI', 'display', 'noBlink',
        'process', 'getBand', 'running', 'beginSD', 'drawBMP', 'lowByte', 'setBand',
        'release', 'bitRead', 'prepare', 'pointTo', 'readRed', 'setMode', 'noFill',
        'remove', 'listen', 'stroke', 'detach', 'attach', 'noTone', 'exists', 'buffer',
        'height', 'bitSet', 'circle', 'config', 'cursor', 'random', 'IRread', 'setDNS',
        'endSMS', 'getKey', 'micros', 'millis', 'begin', 'print', 'write', 'ready',
        'flush', 'width', 'isPIN', 'blink', 'clear', 'press', 'mkdir', 'rmdir', 'close',
        'point', 'yield', 'image', 'BSSID', 'click', 'delay', 'read', 'text', 'move',
        'peek', 'beep', 'rect', 'line', 'open', 'seek', 'fill', 'size', 'turn', 'stop',
        'home', 'find', 'step', 'tone', 'sqrt', 'RSSI', 'SSID', 'end', 'bit', 'tan',
        'cos', 'sin', 'pow', 'map', 'abs', 'max', 'min', 'get', 'run', 'put',
        'isAlphaNumeric', 'isAlpha', 'isAscii', 'isWhitespace', 'isControl', 'isDigit',
        'isGraph', 'isLowerCase', 'isPrintable', 'isPunct', 'isSpace', 'isUpperCase',
        'isHexadecimalDigit'}

    # do not highlight
    suppress_highlight = {
        'namespace', 'template', 'mutable', 'using', 'asm', 'typeid',
        'typename', 'this', 'alignof', 'constexpr', 'decltype', 'noexcept',
        'static_assert', 'thread_local', 'restrict'}

    def get_tokens_unprocessed(self, text, stack=('root',)):
        for index, token, value in CppLexer.get_tokens_unprocessed(self, text, stack):
            if value in self.structure:
                yield index, Name.Builtin, value
            elif value in self.operators:
                yield index, Operator, value
            elif value in self.variables:
                yield index, Keyword.Reserved, value
            elif value in self.suppress_highlight:
                yield index, Name, value
            elif token is Name and value in self.functions:
                yield index, Name.Builtin, value
            else:
                yield index, token, value


class CharmciLexer(CppLexer):
    """
    For `Charm++ <https://charm.cs.illinois.edu>`_ interface files (.ci).
    """

    name = 'Charmci'
    aliases = ['charmci']
    filenames = ['*.ci']
    version_added = '2.4'

    mimetypes = []

    tokens = {
        'keywords': [
            (r'(module)(\s+)', bygroups(Keyword, Text), 'classname'),
            (words(('mainmodule', 'mainchare', 'chare', 'array', 'group',
                    'nodegroup', 'message', 'conditional')), Keyword),
            (words(('entry', 'aggregate', 'threaded', 'sync', 'exclusive',
                    'nokeep', 'notrace', 'immediate', 'expedited', 'inline',
                    'local', 'python', 'accel', 'readwrite', 'writeonly',
                    'accelblock', 'memcritical', 'packed', 'varsize',
                    'initproc', 'initnode', 'initcall', 'stacksize',
                    'createhere', 'createhome', 'reductiontarget', 'iget',
                    'nocopy', 'mutable', 'migratable', 'readonly')), Keyword),
            inherit,
        ],
    }


class OmgIdlLexer(CLexer):
    """
    Lexer for Object Management Group Interface Definition Language.
    """

    name = 'OMG Interface Definition Language'
    url = 'https://www.omg.org/spec/IDL/About-IDL/'
    aliases = ['omg-idl']
    filenames = ['*.idl', '*.pidl']
    mimetypes = []
    version_added = '2.9'

    scoped_name = r'((::)?\w+)+'

    tokens = {
        'values': [
            (words(('true', 'false'), prefix=r'(?i)', suffix=r'\b'), Number),
            (r'([Ll]?)(")', bygroups(String.Affix, String.Double), 'string'),
            (r'([Ll]?)(\')(\\[^\']+)(\')',
                bygroups(String.Affix, String.Char, String.Escape, String.Char)),
            (r'([Ll]?)(\')(\\\')(\')',
                bygroups(String.Affix, String.Char, String.Escape, String.Char)),
            (r'([Ll]?)(\'.\')', bygroups(String.Affix, String.Char)),
            (r'[+-]?\d+(\.\d*)?[Ee][+-]?\d+', Number.Float),
            (r'[+-]?(\d+\.\d*)|(\d*\.\d+)([Ee][+-]?\d+)?', Number.Float),
            (r'(?i)[+-]?0x[0-9a-f]+', Number.Hex),
            (r'[+-]?[1-9]\d*', Number.Integer),
            (r'[+-]?0[0-7]*', Number.Oct),
            (r'[\+\-\*/%^&\|~]', Operator),
            (words(('<<', '>>')), Operator),
            (scoped_name, Name),
            (r'[{};:,<>\[\]]', Punctuation),
        ],
        'annotation_params': [
            include('whitespace'),
            (r'\(', Punctuation, '#push'),
            include('values'),
            (r'=', Punctuation),
            (r'\)', Punctuation, '#pop'),
        ],
        'annotation_params_maybe': [
            (r'\(', Punctuation, 'annotation_params'),
            include('whitespace'),
            default('#pop'),
        ],
        'annotation_appl': [
            (r'@' + scoped_name, Name.Decorator, 'annotation_params_maybe'),
        ],
        'enum': [
            include('whitespace'),
            (r'[{,]', Punctuation),
            (r'\w+', Name.Constant),
            include('annotation_appl'),
            (r'\}', Punctuation, '#pop'),
        ],
        'root': [
            include('whitespace'),
            (words((
                'typedef', 'const',
                'in', 'out', 'inout', 'local',
            ), prefix=r'(?i)', suffix=r'\b'), Keyword.Declaration),
            (words((
                'void', 'any', 'native', 'bitfield',
                'unsigned', 'boolean', 'char', 'wchar', 'octet', 'short', 'long',
                'int8', 'uint8', 'int16', 'int32', 'int64', 'uint16', 'uint32', 'uint64',
                'float', 'double', 'fixed',
                'sequence', 'string', 'wstring', 'map',
            ), prefix=r'(?i)', suffix=r'\b'), Keyword.Type),
            (words((
                '@annotation', 'struct', 'union', 'bitset', 'interface',
                'exception', 'valuetype', 'eventtype', 'component',
            ), prefix=r'(?i)', suffix=r'(\s+)(\w+)'), bygroups(Keyword, Whitespace, Name.Class)),
            (words((
                'abstract', 'alias', 'attribute', 'case', 'connector',
                'consumes', 'context', 'custom', 'default', 'emits', 'factory',
                'finder', 'getraises', 'home', 'import', 'manages', 'mirrorport',
                'multiple', 'Object', 'oneway', 'primarykey', 'private', 'port',
                'porttype', 'provides', 'public', 'publishes', 'raises',
                'readonly', 'setraises', 'supports', 'switch', 'truncatable',
                'typeid', 'typename', 'typeprefix', 'uses', 'ValueBase',
            ), prefix=r'(?i)', suffix=r'\b'), Keyword),
            (r'(?i)(enum|bitmask)(\s+)(\w+)',
                bygroups(Keyword, Whitespace, Name.Class), 'enum'),
            (r'(?i)(module)(\s+)(\w+)',
                bygroups(Keyword.Namespace, Whitespace, Name.Namespace)),
            (r'(\w+)(\s*)(=)', bygroups(Name.Constant, Whitespace, Operator)),
            (r'[\(\)]', Punctuation),
            include('values'),
            include('annotation_appl'),
        ],
    }


class PromelaLexer(CLexer):
    """
    For the Promela language used with SPIN.
    """
    
    name = 'Promela'
    aliases = ['promela']
    filenames = ['*.pml', '*.prom', '*.prm', '*.promela', '*.pr', '*.pm']
    mimetypes = ['text/x-promela']
    url = 'https://spinroot.com/spin/whatispin.html'
    version_added = '2.18'

    # Promela's language reference:
    # https://spinroot.com/spin/Man/promela.html
    # Promela's grammar definition:
    # https://spinroot.com/spin/Man/grammar.html

    tokens = {
        'statements': [
            (r'(\[\]|<>|/\\|\\/)|[UWV]\b', Operator), # LTL Operators
            (r'@', Punctuation), #remoterefs
            (r'(\.)([a-zA-Z_]\w*)', bygroups(Operator, Name.Attribute)),
            inherit
        ],
        'types': [
            # Predefined (data types)
            (words((
                'bit', 'bool', 'byte', 'pid', 'short', 'int', 'unsigned'),
                suffix=r'\b'),
             Keyword.Type),
        ],
        'keywords': [
            # ControlFlow
            (words((
                'atomic', 'break', 'd_step', 'do', 'od', 'for', 'in', 'goto',
                'if', 'fi', 'unless'), suffix=r'\b'),
             Keyword),
            # BasicStatements
            (words((
                'assert', 'get_priority', 'printf', 'printm', 'set_priority'),
                suffix=r'\b'),
             Name.Builtin),
            # Embedded C Code
            (words((
                'c_code', 'c_decl', 'c_expr', 'c_state', 'c_track'),
                suffix=r'\b'),
             Keyword),
            # Predefined (local/global variables)
            (words((
                '_', '_last', '_nr_pr', '_pid', '_priority', 'else', 'np_',
                'STDIN'), suffix=r'\b'),
             Name.Builtin),
            # Predefined (functions)
            (words((
                'empty', 'enabled', 'eval', 'full', 'len', 'nempty', 'nfull',
                'pc_value'), suffix=r'\b'),
             Name.Builtin),
            # Predefined (operators)
            (r'run\b', Operator.Word),
            # Declarators
            (words((
                'active', 'chan', 'D_proctype', 'hidden', 'init', 'local',
                'mtype', 'never', 'notrace', 'proctype', 'show', 'trace',
                'typedef', 'xr', 'xs'), suffix=r'\b'),
             Keyword.Declaration),
            # Declarators (suffixes)
            (words((
                'priority', 'provided'), suffix=r'\b'),
             Keyword),
            # MetaTerms (declarators)
            (words((
                'inline', 'ltl', 'select'), suffix=r'\b'),
             Keyword.Declaration),
            # MetaTerms (keywords)
            (r'skip\b', Keyword),
        ],
    }


class _FlexCLexer(CLexer):
    tokens = {
        'keywords': [
            (words(('yylex', 'yyleng', 'yytext', 'yymore', 'yyless', 'yywrap',
                    'yyin', 'yyout', 'yylineno', 'YYSTATE', 'YY_START',
                    'BEGIN', 'INITIAL', 'REJECT', 'ECHO', 'input', 'unput',
                    'yyinput', 'yyunput', 'yy_push_state', 'yy_pop_state',
                    'yy_top_state'), suffix=r'\b'), Name.Builtin),
            inherit,
        ],
    }


class FlexLexer(RegexLexer):
    """
    Lexer for `Flex <https://github.com/westes/flex>`_ scanner definitions.
    """

    name = 'Flex'
    aliases = ['flex', 'lex']
    filenames = ['*.lex', '*.l']
    mimetypes = ['text/x-lex']
    url = 'https://github.com/westes/flex'
    version_added = '2.22'

    tokens = {
        'root': [
            (r'^%%[ \t]*(?:\r?\n|$)', Comment.Preproc, 'rules'),
            (r'^%\{[^\S\n]*(?:\n|$)', Comment.Preproc, 'verbatim'),
            (r'^(%top)([ \t]*)(\{)',
             bygroups(Keyword, Whitespace, Punctuation), 'c-block'),
            (r'^(%option|%s|%x|%array|%pointer)\b', Keyword, 'directive'),
            (r'^([a-zA-Z_][\w-]*)([ \t]+)',
             bygroups(Name.Constant, Whitespace), 'definition-pattern'),
            (r'^[ \t]+[^\n]*', using(_FlexCLexer)),
            (r'/\*', Comment.Multiline, 'comment'),
            (r'[ \t\r]+|\n', Whitespace),
            (r'\S+', Text),
        ],
        'directive': [
            (r'\n', Whitespace, '#pop'),
            (r'[ \t]+', Whitespace),
            (r'"(?:\\.|[^"\\\n])*"', String),
            (r'[\w-]+', Name.Attribute),
            (r'=', Operator),
            (r'[^\s\w=-]+', Text),
        ],
        # Flex copies everything in %{ ... %} to the generated C source.
        'verbatim': [
            (r'^%\}[^\S\n]*(?:\n|$)', Comment.Preproc, '#pop'),
            (r'(?s:.+?)(?=^%\}[^\S\n]*(?:\n|$)|\Z)', using(_FlexCLexer)),
        ],
        'rules': [
            (r'^%%[ \t]*(?:\r?\n|$)', Comment.Preproc, ('#pop', 'usercode')),
            (r'^%\{[^\S\n]*(?:\n|$)', Comment.Preproc, 'verbatim'),
            # Start condition scopes enclose rules, not C statements.
            (r'^(<[^>\n]*>)([ \t]*)(\{)([ \t]*)(\n|$)',
             bygroups(Name.Label, Whitespace, Punctuation, Whitespace, Whitespace), 'scope'),
            (r'^\}[ \t]*(?:\r?\n|$)', Punctuation),
            (r'^[ \t]+[^\n]*', using(_FlexCLexer)),
            (r'[ \t\r]+', Whitespace),
            (r'\n', Whitespace),
            default('rule-pattern'),
        ],
        'scope': [
            (r'^[ \t]*\}[ \t]*(?:\r?\n|$)', Punctuation, '#pop'),
            (r'^([ \t]*)(<[^>\n]*>)([ \t]*)(\{)([ \t]*)(\n|$)',
             bygroups(Whitespace, Name.Label, Whitespace, Punctuation,
                      Whitespace, Whitespace), 'scope'),
            (r'^[ \t]+(?=\S)', Whitespace),
            include('rules'),
        ],
        'definition-pattern': [
            (r'\n', Whitespace, '#pop'),
            (r'[ \t]+', Whitespace, '#pop'),
            include('pattern'),
        ],
        'rule-pattern': [
            (r'[ \t]+', Whitespace, ('#pop', 'rule-action')),
            (r'\n', Whitespace, '#pop'),
            include('pattern'),
        ],
        'pattern': [
            (r'\(\?#', Comment.Multiline, 'pattern-comment'),
            (r'\(\?[is]*x[isx]*(?:-[isx]+)?:', Operator, 'extended-pattern'),
            (r'<<EOF>>', Keyword),
            (r'<[^>\n]*>', Name.Label),
            (r'\{[a-zA-Z_][\w-]*\}', Name.Constant),
            (r'\{\d+(?:,\d*)?\}', Number),
            (r'\[\^?\]', String.Regex, 'character-class'),
            (r'\[', String.Regex, 'character-class'),
            (r'"', String, 'pattern-string'),
            (r'\\[^\n]', String.Escape),
            (r'[|/*+?^$.(){}-]', Operator),
            (r'[^\s\["\\<>{}|/*+?^$.()-]+', String.Regex),
            (r'.', String.Regex),
        ],
        'extended-pattern': [
            (r'\s+', Whitespace),
            (r'/\*', Comment.Multiline, 'comment'),
            (r'\(\?#', Comment.Multiline, 'pattern-comment'),
            (r'\(', Operator, '#push'),
            (r'\)', Operator, '#pop'),
            include('pattern'),
        ],
        'pattern-comment': [
            (r'[^)]+', Comment.Multiline),
            (r'\)', Comment.Multiline, '#pop'),
        ],
        'character-class': [
            (r'\[:\^?[a-z]+:\]', String.Regex),
            (r'\\[^\n]', String.Escape),
            (r'\]', String.Regex, '#pop'),
            (r'[^\]\\\n]+', String.Regex),
            (r'\n', Whitespace, '#pop'),
            (r'\\', String.Regex),
        ],
        'pattern-string': [
            (r'\\[^\n]', String.Escape),
            (r'"', String, '#pop'),
            (r'[^"\\\n]+', String),
            (r'\n', Whitespace, '#pop'),
            (r'\\', String),
        ],
        'rule-action': [
            (r'\{', Punctuation, ('#pop', 'c-block')),
            default(('#pop', 'c-line')),
        ],
        'c-line': [
            (r'/\*', Comment.Multiline, 'comment'),
            (r'//[^\n]*', Comment.Single),
            (r'"', String.Double, 'c-string'),
            (r"'", String.Char, 'c-char'),
            (r'\\\n', Whitespace),
            (r'[^\'"/\n\\]+', using(_FlexCLexer)),
            (r'[/\\]', using(_FlexCLexer)),
            (r'\n', Whitespace, '#pop'),
        ],
        # Consume C strings and comments before braces so they cannot affect
        # nesting. Other C fragments are delegated to the C lexer.
        'c-block': [
            (r'^[ \t]*\#(?:[^\n\\]|\\[^\n]|\\\n)*', using(_FlexCLexer)),
            (r'/\*', Comment.Multiline, 'comment'),
            (r'//[^\n]*', Comment.Single),
            (r'"', String.Double, 'c-string'),
            (r"'", String.Char, 'c-char'),
            (r'\{', Punctuation, '#push'),
            (r'\}', Punctuation, '#pop'),
            (r'[^{}\'"/\n]+', using(_FlexCLexer)),
            (r'\n', Whitespace),
            (r'/', Operator),
        ],
        'c-string': [
            (r'\\[\s\S]', String.Escape),
            (r'"', String.Double, '#pop'),
            (r'[^"\\]+', String.Double),
            (r'\\', String.Double),
        ],
        'c-char': [
            (r'\\[\s\S]', String.Escape),
            (r"'", String.Char, '#pop'),
            (r"[^'\\]+", String.Char),
            (r'\\', String.Char),
        ],
        'comment': [
            (r'[^*]+', Comment.Multiline),
            (r'\*/', Comment.Multiline, '#pop'),
            (r'\*', Comment.Multiline),
        ],
        'usercode': [
            (r'[\s\S]+', using(_FlexCLexer)),
        ],
    }
