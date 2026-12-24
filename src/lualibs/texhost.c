#include <stdio.h>
#include <lua.h>
#include <lauxlib.h>

/* What mplibstuff.c expects from LuaTeX: whether TeX is there, and its normal_warning. The host
   belongs to the Lua state opened last. */

int lua_only = 1;

static lua_State *host_state = NULL;

void normal_warning(const char *tag, const char *message);

void normal_warning(const char *tag, const char *message)
{
    lua_State *L = host_state;
    if (L == NULL || lua_getfield(L, LUA_REGISTRYINDEX, "lisptex.mplib.warning") != LUA_TFUNCTION) {
        if (L != NULL)
            lua_pop(L, 1);
        return;
    }
    lua_pushstring(L, tag);
    lua_pushstring(L, message);
    lua_call(L, 2, 0);
}

/* Called with the warning function, or with nil when Lua runs without TeX. */
int lisptex_mplib_host(lua_State *L)
{
    lua_settop(L, 1);
    lua_only = lua_isnil(L, 1);
    host_state = L;
    lua_setfield(L, LUA_REGISTRYINDEX, "lisptex.mplib.warning");
    return 0;
}
