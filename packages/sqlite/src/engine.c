// SQLite itself. The files in 'sqlite' are the ones from https://sqlite.org/download.html without any change.
#ifdef JEZ_THREADS
#define SQLITE_THREADSAFE 2  // Only one thread at a time uses a connection, which 'sqlite.jez' makes sure of.
#else
#define SQLITE_THREADSAFE 0
#endif
#define SQLITE_API __attribute__((visibility("hidden")))  // so that a library with another version can't get in the way
#define SQLITE_DQS 0                 // "x" is always a name, and never a text
#define SQLITE_DEFAULT_FOREIGN_KEYS 1
#define SQLITE_DEFAULT_MEMSTATUS 0
#define SQLITE_ENABLE_FTS5
#define SQLITE_ENABLE_MATH_FUNCTIONS
#define SQLITE_ENABLE_RTREE
#define SQLITE_LIKE_DOESNT_MATCH_BLOBS
#define SQLITE_OMIT_DEPRECATED
#define SQLITE_OMIT_LOAD_EXTENSION
#define SQLITE_OMIT_SHARED_CACHE
#include "sqlite/sqlite3.c"
