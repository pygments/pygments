"""
    pygments.lexers._redis_builtins
    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

    Redis command names, grouped by command group, and the keyword
    arguments commonly given to them.

    :copyright: Copyright 2006-present by the Pygments team, see AUTHORS.
    :license: BSD, see LICENSE for details.
"""

COMMANDS = {
    'string': (
        'APPEND', 'DECR', 'DECRBY', 'GET', 'GETDEL', 'GETEX', 'GETRANGE',
        'GETSET', 'INCR', 'INCRBY', 'INCRBYFLOAT', 'LCS', 'MGET', 'MSET',
        'MSETNX', 'PSETEX', 'SET', 'SETEX', 'SETNX', 'SETRANGE', 'STRLEN',
        'SUBSTR',
    ),
    'bitmap': (
        'BITCOUNT', 'BITFIELD', 'BITFIELD_RO', 'BITOP', 'BITPOS', 'GETBIT',
        'SETBIT',
    ),
    'hash': (
        'HDEL', 'HEXISTS', 'HEXPIRE', 'HEXPIREAT', 'HEXPIRETIME', 'HGET',
        'HGETALL', 'HGETDEL', 'HGETEX', 'HINCRBY', 'HINCRBYFLOAT', 'HKEYS',
        'HLEN', 'HMGET', 'HMSET', 'HPERSIST', 'HPEXPIRE', 'HPEXPIREAT',
        'HPEXPIRETIME', 'HPTTL', 'HRANDFIELD', 'HSCAN', 'HSET', 'HSETEX',
        'HSETNX', 'HSTRLEN', 'HTTL', 'HVALS',
    ),
    'list': (
        'BLMOVE', 'BLMPOP', 'BLPOP', 'BRPOP', 'BRPOPLPUSH', 'LINDEX',
        'LINSERT', 'LLEN', 'LMOVE', 'LMPOP', 'LPOP', 'LPOS', 'LPUSH',
        'LPUSHX', 'LRANGE', 'LREM', 'LSET', 'LTRIM', 'RPOP', 'RPOPLPUSH',
        'RPUSH', 'RPUSHX',
    ),
    'set': (
        'SADD', 'SCARD', 'SDIFF', 'SDIFFSTORE', 'SINTER', 'SINTERCARD',
        'SINTERSTORE', 'SISMEMBER', 'SMEMBERS', 'SMISMEMBER', 'SMOVE',
        'SPOP', 'SRANDMEMBER', 'SREM', 'SSCAN', 'SUNION', 'SUNIONSTORE',
    ),
    'sorted_set': (
        'BZMPOP', 'BZPOPMAX', 'BZPOPMIN', 'ZADD', 'ZCARD', 'ZCOUNT',
        'ZDIFF', 'ZDIFFSTORE', 'ZINCRBY', 'ZINTER', 'ZINTERCARD',
        'ZINTERSTORE', 'ZLEXCOUNT', 'ZMPOP', 'ZMSCORE', 'ZPOPMAX',
        'ZPOPMIN', 'ZRANDMEMBER', 'ZRANGE', 'ZRANGEBYLEX', 'ZRANGEBYSCORE',
        'ZRANGESTORE', 'ZRANK', 'ZREM', 'ZREMRANGEBYLEX', 'ZREMRANGEBYRANK',
        'ZREMRANGEBYSCORE', 'ZREVRANGE', 'ZREVRANGEBYLEX',
        'ZREVRANGEBYSCORE', 'ZREVRANK', 'ZSCAN', 'ZSCORE', 'ZUNION',
        'ZUNIONSTORE',
    ),
    'stream': (
        'XACK', 'XADD', 'XAUTOCLAIM', 'XCLAIM', 'XDEL', 'XLEN', 'XPENDING',
        'XGROUP', 'XINFO', 'XRANGE', 'XREAD', 'XREADGROUP', 'XREVRANGE',
        'XSETID', 'XTRIM',
    ),
    'hyperloglog': (
        'PFADD', 'PFCOUNT', 'PFDEBUG', 'PFMERGE', 'PFSELFTEST',
    ),
    'geo': (
        'GEOADD', 'GEODIST', 'GEOHASH', 'GEOPOS', 'GEORADIUS',
        'GEORADIUS_RO', 'GEORADIUSBYMEMBER', 'GEORADIUSBYMEMBER_RO',
        'GEOSEARCH', 'GEOSEARCHSTORE',
    ),
    'generic': (
        'COPY', 'DEL', 'DUMP', 'EXISTS', 'EXPIRE', 'EXPIREAT', 'EXPIRETIME',
        'KEYS', 'MIGRATE', 'MOVE', 'OBJECT', 'PERSIST', 'PEXPIRE',
        'PEXPIREAT', 'PEXPIRETIME', 'PTTL', 'RANDOMKEY', 'RENAME',
        'RENAMENX', 'RESTORE', 'SCAN', 'SORT', 'SORT_RO', 'TOUCH', 'TTL',
        'TYPE', 'UNLINK', 'WAIT', 'WAITAOF',
    ),
    'transactions': (
        'DISCARD', 'EXEC', 'MULTI', 'UNWATCH', 'WATCH',
    ),
    'pubsub': (
        'PSUBSCRIBE', 'PUBLISH', 'PUBSUB', 'PUNSUBSCRIBE', 'SPUBLISH',
        'SSUBSCRIBE', 'SUBSCRIBE', 'SUNSUBSCRIBE', 'UNSUBSCRIBE',
    ),
    'scripting': (
        'EVAL', 'EVAL_RO', 'EVALSHA', 'EVALSHA_RO', 'FCALL', 'FCALL_RO',
        'FUNCTION', 'SCRIPT',
    ),
    'connection': (
        'AUTH', 'CLIENT', 'ECHO', 'HELLO', 'PING', 'QUIT', 'RESET',
        'SELECT',
    ),
    'server': (
        'ACL', 'BGREWRITEAOF', 'BGSAVE', 'COMMAND', 'CONFIG', 'DBSIZE',
        'DEBUG', 'FAILOVER', 'FLUSHALL', 'FLUSHDB', 'INFO', 'LASTSAVE',
        'LATENCY', 'LOLWUT', 'MEMORY', 'MODULE', 'MONITOR', 'PSYNC',
        'REPLCONF', 'REPLICAOF', 'ROLE', 'SAVE', 'SHUTDOWN', 'SLAVEOF',
        'SLOWLOG', 'SWAPDB', 'SYNC', 'TIME',
    ),
    'cluster': (
        'ASKING', 'CLUSTER', 'READONLY', 'READWRITE',
    ),
    'sentinel': (
        'SENTINEL',
    ),
}

# Commands that take a sub-command as their first argument.
SUBCOMMAND_PARENTS = (
    'ACL', 'CLIENT', 'CLUSTER', 'COMMAND', 'CONFIG', 'DEBUG', 'FUNCTION',
    'LATENCY', 'MEMORY', 'MODULE', 'OBJECT', 'PFDEBUG', 'PUBSUB', 'SCRIPT',
    'SENTINEL', 'SLOWLOG', 'XGROUP', 'XINFO',
)

# Sub-commands whose next argument is a key.
KEY_SUBCOMMAND_PARENTS = ('MEMORY', 'OBJECT', 'PFDEBUG', 'XGROUP', 'XINFO')

# Commands whose first argument is not a key.
NO_KEY_COMMANDS = (
    'AUTH', 'BITOP', 'DISCARD', 'ECHO', 'EVAL', 'EVAL_RO', 'EVALSHA',
    'EVALSHA_RO', 'EXEC', 'FCALL', 'FCALL_RO', 'FLUSHALL', 'FLUSHDB', 'HELLO',
    'INFO', 'KEYS', 'MULTI', 'PING', 'PSUBSCRIBE', 'PUBLISH', 'PUNSUBSCRIBE',
    'SCAN', 'SELECT', 'SPUBLISH', 'SSUBSCRIBE', 'SUBSCRIBE', 'SUNSUBSCRIBE',
    'UNSUBSCRIBE', 'UNWATCH', 'XREAD', 'XREADGROUP',
    'BGREWRITEAOF', 'BGSAVE', 'DBSIZE', 'FAILOVER', 'LASTSAVE', 'LOLWUT',
    'MIGRATE', 'MONITOR', 'PSYNC', 'REPLCONF', 'REPLICAOF', 'ROLE', 'SAVE',
    'SHUTDOWN', 'SLAVEOF', 'SYNC', 'TIME', 'WAIT', 'WAITAOF',
)

# Keyword arguments, flags and enumerated values.
OPTIONS = (
    'ABSTTL', 'AFTER', 'AGGREGATE', 'ALPHA', 'ANY', 'ASC', 'ASYNC',
    'BEFORE', 'BLOCK', 'BTYPE', 'BY', 'BYBOX', 'BYLEX', 'BYRADIUS',
    'BYSCORE', 'CH', 'CONSUMER', 'COPY', 'COUNT', 'DB', 'DESC', 'EX',
    'EXAT', 'EXPIRE', 'FIELDS', 'FNX', 'FORCE', 'FROMLONLAT', 'FROMMEMBER',
    'FXX', 'GET', 'GROUP', 'GT', 'ID', 'IDLE', 'INCR', 'JUSTID', 'KEEPTTL',
    'KEYS', 'LASTID', 'LEFT', 'LEN', 'LIMIT', 'LT', 'MATCH', 'MAX',
    'MAXLEN', 'MIN', 'MINID', 'MKSTREAM', 'NOACK', 'NOMKSTREAM', 'NX',
    'OVERFLOW', 'PERSIST', 'PX', 'PXAT', 'RANK', 'REPLACE', 'REV', 'RIGHT',
    'SET', 'STORE', 'STOREDIST', 'STREAMS', 'SUM', 'SYNC', 'TIME', 'TYPE',
    'WEIGHTS', 'WITHCOORD', 'WITHDIST', 'WITHHASH', 'WITHSCORE',
    'WITHSCORES', 'WITHVALUES', 'XX',
    'ABORT', 'NO', 'NOSAVE', 'NOW', 'ONE', 'SCHEDULE', 'TO',
)
