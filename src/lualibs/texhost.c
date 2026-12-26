#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <lua.h>
#include <lauxlib.h>

/* What the linked parts of LuaTeX ask of TeX. The registry holds a table of functions of the
   engine under HOST, or nothing when Lua runs without TeX. */

#define HOST "lisptex.host"

/* For mplibstuff.c, which knows no Lua state. Both belong to the state opened last. */
int lua_only = 1;
static lua_State *warning_state = NULL;

void normal_warning(const char *tag, const char *message);

static int push_host_function(lua_State *L, const char *name)
{
    if (lua_getfield(L, LUA_REGISTRYINDEX, HOST) != LUA_TTABLE) {
        lua_pop(L, 1);
        return 0;
    }
    lua_getfield(L, -1, name);
    lua_remove(L, -2);
    if (lua_isnil(L, -1)) {
        lua_pop(L, 1);
        return 0;
    }
    return 1;
}

void normal_warning(const char *tag, const char *message)
{
    if (warning_state != NULL && push_host_function(warning_state, "warning")) {
        lua_pushstring(warning_state, tag);
        lua_pushstring(warning_state, message);
        lua_call(warning_state, 2, 0);
    }
}

static void record_input(lua_State *L, const char *name)
{
    if (push_host_function(L, "record_input")) {
        lua_pushstring(L, name == NULL ? "(null)" : name);
        lua_call(L, 1, 0);
    }
}

void recorder_record_input(const char *name)
{
    if (warning_state != NULL && name != NULL)
        record_input(warning_state, name);
}

void normal_error(const char *tag, const char *message)
{
    fprintf(stderr, "! error: (%s): %s\n", tag ? tag : "", message ? message : "");
    exit(1);
}

void formatted_error(const char *tag, const char *fmt, ...)
{
    va_list ap;
    fprintf(stderr, "! error: (%s): ", tag ? tag : "");
    va_start(ap, fmt);
    vfprintf(stderr, fmt, ap);
    va_end(ap);
    fputc('\n', stderr);
    exit(1);
}

void *xmalloc(size_t size)
{
    void *p = malloc(size ? size : 1);
    if (!p) {
        perror("xmalloc");
        exit(1);
    }
    return p;
}

void *xcalloc(size_t count, size_t size)
{
    void *p = calloc(count ? count : 1, size ? size : 1);
    if (!p) {
        perror("xcalloc");
        exit(1);
    }
    return p;
}

void *xrealloc(void *ptr, size_t size)
{
    void *p = realloc(ptr, size ? size : 1);
    if (!p) {
        perror("xrealloc");
        exit(1);
    }
    return p;
}

char *xstrdup(const char *s)
{
    size_t n = strlen(s) + 1;
    char *p = xmalloc(n);
    memcpy(p, s, n);
    return p;
}

int readbinfile(FILE *f, unsigned char **buf, int *size_out)
{
    long size;
    if (fseek(f, 0, SEEK_END) == 0) {
        size = ftell(f);
        if (size > 0) {
            unsigned char *data = xmalloc((size_t) size);
            if (fseek(f, 0, SEEK_SET) == 0 && fread(data, (size_t) size, 1, f) == 1) {
                *buf = data;
                *size_out = (int) size;
                return 1;
            }
            free(data);
        } else if (size == 0) {
            *buf = NULL;
            *size_out = 0;
            return 1;
        }
    }
    return 0;
}

static int batch_mode(lua_State *L)
{
    int batch = 0;
    if (push_host_function(L, "batch_mode")) {
        lua_call(L, 0, 1);
        batch = lua_toboolean(L, -1);
        lua_pop(L, 1);
    }
    return batch;
}

static int refuse_stdin(lua_State *L)
{
    lua_pushnil(L);
    lua_pushstring(L, "reading from stdin is disabled in batch mode");
    return 2;
}

/* luatex_loadfile and luatex_dofile of luastuff.c */

static int tex_loadfile(lua_State *L)
{
    const char *fname = luaL_optstring(L, 1, NULL);
    const char *mode = luaL_optstring(L, 2, NULL);
    int env = !lua_isnone(L, 3);
    if (!fname && batch_mode(L))
        return refuse_stdin(L);
    if (luaL_loadfilex(L, fname, mode) == LUA_OK) {
        record_input(L, fname);
        if (env) {
            lua_pushvalue(L, 3);
            if (!lua_setupvalue(L, -2, 1))
                lua_pop(L, 1);
        }
        return 1;
    }
    lua_pushnil(L);
    lua_insert(L, -2);
    return 2;
}

static int tex_dofile(lua_State *L)
{
    const char *fname = luaL_optstring(L, 1, NULL);
    int n = lua_gettop(L);
    if (!fname) {
        if (batch_mode(L))
            return refuse_stdin(L);
        if (push_host_function(L, "prompt"))
            lua_call(L, 0, 0);
    }
    if (luaL_loadfile(L, fname) != LUA_OK)
        lua_error(L);
    record_input(L, fname);
    lua_call(L, 0, LUA_MULTRET);
    return lua_gettop(L) - n;
}

int lisptex_open_files(lua_State *L)
{
    lua_register(L, "dofile", tex_dofile);
    lua_register(L, "loadfile", tex_loadfile);
    return 0;
}

/* Called with the table of functions, or with nil when Lua runs without TeX. */
int lisptex_set_host(lua_State *L)
{
    lua_settop(L, 1);
    lua_only = lua_isnil(L, 1);
    warning_state = L;
    lua_setfield(L, LUA_REGISTRYINDEX, HOST);
    return 0;
}
