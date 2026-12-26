/*
** Time limit for the Lua toolbox: stops a script from outside, whatever it
** is doing.
**
** The Haskell side owns a stop flag, an int it sets when the time is up (or
** when the call is cancelled). Here, everything a script can spend time in
** looks at it:
**
**   - Lua code, through a count hook: every HOOK_COUNT instructions until the
**     flag is set, then at every single one. `pcall` catches the error of the
**     first hit like any other, but the next instruction raises it again, so a
**     script cannot go on.
**   - C functions of the standard library that can loop without running an
**     instruction: the ones below and the patterns in lua_patterns.c.
**   - The toolbox's own functions, before and after each call
**     (lua_memlimit.c); while they wait, the Haskell side ends them.
**
** Lua runs some code with hooks off, which would escape:
**
**   - finalizers: a `__gc` metamethod is refused;
**   - the message handler of an `xpcall` whose function the hook stopped: the
**     handler is not called then;
**   - the `__close` metamethods of a coroutine the hook stopped: they are not
**     run then.
**
** The functions here hold no original as an upvalue, and the toolbox leaves
** only `traceback` and `getinfo` in `debug`, so a script cannot get at what
** they replace. The state is not used again after a stop.
*/
#include <lua.h>
#include <lauxlib.h>
#include <lualib.h>
#include <limits.h>
#include <string.h>

#define HOOK_COUNT 1000

/* From lua_memlimit.c. */
void agents_wrap_hsfunctions(lua_State *L);

/* Its address is the registry key of the pointer to the stop flag. */
static const char flag_key = 0;
static const volatile int never = 0;

/* The stop flag of a state; one that is never set when it has none. */
const volatile int *agents_timelimit_flag(lua_State *L)
{
  luaL_checkstack(L, 1, NULL);
  lua_rawgetp(L, LUA_REGISTRYINDEX, &flag_key);
  const volatile int *flag = (const volatile int *)lua_touserdata(L, -1);
  lua_pop(L, 1);
  return flag == NULL ? &never : flag;
}

int agents_timelimit_error(lua_State *L)
{
  return luaL_error(L, "the script was stopped (time limit or cancelled)");
}

static void check_stop(lua_State *L)
{
  if (*agents_timelimit_flag(L)) {
    agents_timelimit_error(L);
  }
}

/* For the Haskell side. The caller makes sure there is a free stack slot. */
int agents_timelimit_stopped(lua_State *L)
{
  return *agents_timelimit_flag(L);
}

static void count_hook(lua_State *L, lua_Debug *ar)
{
  (void)ar;
  if (*agents_timelimit_flag(L)) {
    lua_sethook(L, count_hook, LUA_MASKCOUNT, 1);
    agents_timelimit_error(L);
  }
}

/*
** Makes a state stop when *flag is not 0. The flag must outlive the state.
** Coroutines get the hook of the thread that creates them.
*/
void agents_timelimit_install(lua_State *L, const volatile int *flag)
{
  lua_pushlightuserdata(L, (void *)flag);
  lua_rawsetp(L, LUA_REGISTRYINDEX, &flag_key);
  lua_sethook(L, count_hook, LUA_MASKCOUNT, HOOK_COUNT);
  agents_wrap_hsfunctions(L);
}

/* ---------------------------------------------------------------------------
** Replacements. They behave as the functions of Lua 5.4 they are written
** after (lbaselib.c, lcorolib.c, ltablib.c, lstrlib.c), but for the stop.
** ------------------------------------------------------------------------- */

static int l_setmetatable(lua_State *L)
{
  int t = lua_type(L, 2);
  luaL_checktype(L, 1, LUA_TTABLE);
  luaL_argexpected(L, t == LUA_TNIL || t == LUA_TTABLE, 2, "nil or table");
  if (luaL_getmetafield(L, 1, "__metatable") != LUA_TNIL) {
    return luaL_error(L, "cannot change a protected metatable");
  }
  lua_settop(L, 2);
  if (t == LUA_TTABLE) {
    /* Lua only finalizes an object whose metatable has the field now. */
    lua_pushliteral(L, "__gc");
    if (lua_rawget(L, 2) != LUA_TNIL) {
      return luaL_error(L, "the __gc metamethod is not available");
    }
    lua_pop(L, 1);
  }
  lua_setmetatable(L, 1);
  return 1;
}

static int finishpcall(lua_State *L, int status, lua_KContext extra)
{
  if (status != LUA_OK && status != LUA_YIELD) {
    lua_pushboolean(L, 0);
    lua_pushvalue(L, -2);
    return 2;
  }
  return lua_gettop(L) - (int)extra;
}

/* Calls the script's message handler, unless the script is being stopped. */
static int message_handler(lua_State *L)
{
  if (*agents_timelimit_flag(L)) {
    return 1;
  }
  lua_pushvalue(L, lua_upvalueindex(1));
  lua_insert(L, 1);
  lua_call(L, lua_gettop(L) - 1, 1);
  return 1;
}

static int l_xpcall(lua_State *L)
{
  int n = lua_gettop(L);
  luaL_checktype(L, 2, LUA_TFUNCTION);
  lua_pushvalue(L, 2);
  lua_pushcclosure(L, message_handler, 1);
  lua_replace(L, 2);
  lua_pushboolean(L, 1);
  lua_pushvalue(L, 1);
  lua_rotate(L, 3, 2);
  int status = lua_pcallk(L, n - 2, LUA_MULTRET, 2, 2, finishpcall);
  return finishpcall(L, status, 2);
}

/* Results of the coroutine now on L, or -1 with the error message on L. */
static int auxresume(lua_State *L, lua_State *co, int narg)
{
  int nres;
  if (!lua_checkstack(co, narg)) {
    lua_pushliteral(L, "too many arguments to resume");
    return -1;
  }
  lua_xmove(L, co, narg);
  int status = lua_resume(co, L, narg, &nres);
  if (status == LUA_OK || status == LUA_YIELD) {
    if (!lua_checkstack(L, nres + 1)) {
      lua_pop(co, nres);
      lua_pushliteral(L, "too many results to resume");
      return -1;
    }
    lua_xmove(co, L, nres);
    return nres;
  }
  lua_xmove(co, L, 1);
  return -1;
}

static int auxwrap(lua_State *L)
{
  lua_State *co = lua_tothread(L, lua_upvalueindex(1));
  int r = auxresume(L, co, lua_gettop(L));
  if (r < 0) {
    int stat = lua_status(co);
    check_stop(L);
    if (stat != LUA_OK && stat != LUA_YIELD) {
      stat = lua_closethread(co, L);
      lua_xmove(co, L, 1);
    }
    if (stat != LUA_ERRMEM && lua_type(L, -1) == LUA_TSTRING) {
      luaL_where(L, 1);
      lua_insert(L, -2);
      lua_concat(L, 2);
    }
    return lua_error(L);
  }
  return r;
}

static int l_cowrap(lua_State *L)
{
  luaL_checktype(L, 1, LUA_TFUNCTION);
  lua_State *co = lua_newthread(L);
  lua_pushvalue(L, 1);
  lua_xmove(L, co, 1);
  lua_pushcclosure(L, auxwrap, 1);
  return 1;
}

static int l_coclose(lua_State *L)
{
  lua_State *co = lua_tothread(L, 1);
  lua_Debug ar;
  luaL_argexpected(L, co, 1, "thread");
  if (L == co) {
    return luaL_error(L, "cannot close a running coroutine");
  }
  if (lua_status(co) == LUA_OK && lua_getstack(co, 0, &ar)) {
    return luaL_error(L, "cannot close a normal coroutine");
  }
  check_stop(L);
  if (lua_closethread(co, L) == LUA_OK) {
    lua_pushboolean(L, 1);
    return 1;
  }
  lua_pushboolean(L, 0);
  lua_xmove(co, L, 1);
  return 2;
}

/* An empty string repeated 2^60 times is still a loop of 2^60. */
static int l_strrep(lua_State *L)
{
  size_t l, lsep;
  const char *s = luaL_checklstring(L, 1, &l);
  lua_Integer n = luaL_checkinteger(L, 2);
  const char *sep = luaL_optlstring(L, 3, "", &lsep);
  const volatile int *stop = agents_timelimit_flag(L);
  if (n <= 0 || l + lsep == 0) {
    lua_pushliteral(L, "");
    return 1;
  }
  if (l + lsep < l || l + lsep > (size_t)INT_MAX / (size_t)n) {
    return luaL_error(L, "resulting string too large");
  }
  size_t total = (size_t)n * l + (size_t)(n - 1) * lsep;
  luaL_Buffer b;
  char *p = luaL_buffinitsize(L, &b, total);
  while (n-- > 1) {
    memcpy(p, s, l);
    p += l;
    if (lsep > 0) {
      memcpy(p, sep, lsep);
      p += lsep;
    }
    if (*stop) {
      return agents_timelimit_error(L);
    }
  }
  memcpy(p, s, l);
  luaL_pushresultsize(&b, total);
  return 1;
}

/* The table functions whose length can be a lie (`__len`, or an argument). */

#define TAB_R 1
#define TAB_W 2
#define TAB_L 4

static int checkfield(lua_State *L, const char *key, int n)
{
  lua_pushstring(L, key);
  return lua_rawget(L, -n) != LUA_TNIL;
}

static void checktab(lua_State *L, int arg, int what)
{
  if (lua_type(L, arg) != LUA_TTABLE) {
    int n = 1;
    if (lua_getmetatable(L, arg) &&
        (!(what & TAB_R) || checkfield(L, "__index", ++n)) &&
        (!(what & TAB_W) || checkfield(L, "__newindex", ++n)) &&
        (!(what & TAB_L) || checkfield(L, "__len", ++n))) {
      lua_pop(L, n);
    } else {
      luaL_checktype(L, arg, LUA_TTABLE);
    }
  }
}

static void move_one(lua_State *L, const volatile int *stop, lua_Integer from, int tt, lua_Integer to)
{
  if (*stop) {
    agents_timelimit_error(L);
  }
  lua_geti(L, 1, from);
  lua_seti(L, tt, to);
}

static int l_tinsert(lua_State *L)
{
  const volatile int *stop = agents_timelimit_flag(L);
  checktab(L, 1, TAB_R | TAB_W | TAB_L);
  lua_Integer pos, e = luaL_intop(+, luaL_len(L, 1), 1);
  switch (lua_gettop(L)) {
    case 2:
      pos = e;
      break;
    case 3:
      pos = luaL_checkinteger(L, 2);
      luaL_argcheck(L, (lua_Unsigned)pos - 1u < (lua_Unsigned)e, 2, "position out of bounds");
      for (lua_Integer i = e; i > pos; i--) {
        move_one(L, stop, i - 1, 1, i);
      }
      break;
    default:
      return luaL_error(L, "wrong number of arguments to 'insert'");
  }
  lua_seti(L, 1, pos);
  return 0;
}

static int l_tremove(lua_State *L)
{
  const volatile int *stop = agents_timelimit_flag(L);
  checktab(L, 1, TAB_R | TAB_W | TAB_L);
  lua_Integer size = luaL_len(L, 1);
  lua_Integer pos = luaL_optinteger(L, 2, size);
  if (pos != size) {
    luaL_argcheck(L, (lua_Unsigned)pos - 1u <= (lua_Unsigned)size, 2, "position out of bounds");
  }
  lua_geti(L, 1, pos);
  for (; pos < size; pos++) {
    move_one(L, stop, pos + 1, 1, pos);
  }
  lua_pushnil(L);
  lua_seti(L, 1, pos);
  return 1;
}

static int l_tmove(lua_State *L)
{
  const volatile int *stop = agents_timelimit_flag(L);
  lua_Integer f = luaL_checkinteger(L, 2);
  lua_Integer e = luaL_checkinteger(L, 3);
  lua_Integer t = luaL_checkinteger(L, 4);
  int tt = !lua_isnoneornil(L, 5) ? 5 : 1;
  checktab(L, 1, TAB_R);
  checktab(L, tt, TAB_W);
  if (e >= f) {
    luaL_argcheck(L, f > 0 || e < LUA_MAXINTEGER + f, 3, "too many elements to move");
    lua_Integer n = e - f + 1;
    luaL_argcheck(L, t <= LUA_MAXINTEGER - n + 1, 4, "destination wrap around");
    if (t > e || t <= f || (tt != 1 && !lua_compare(L, 1, tt, LUA_OPEQ))) {
      for (lua_Integer i = 0; i < n; i++) {
        move_one(L, stop, f + i, tt, t + i);
      }
    } else {
      for (lua_Integer i = n - 1; i >= 0; i--) {
        move_one(L, stop, f + i, tt, t + i);
      }
    }
  }
  lua_pushvalue(L, tt);
  return 1;
}

static void replace(lua_State *L, const char *lib, const luaL_Reg *funcs)
{
  if (lua_getglobal(L, lib) == LUA_TTABLE) {
    luaL_setfuncs(L, funcs, 0);
  }
  lua_pop(L, 1);
}

void agents_patterns_install(lua_State *L);

/* Puts the replacements in the globals. Call it after opening the libraries. */
void agents_timelimit_harden(lua_State *L)
{
  static const luaL_Reg base[] = {
    {"setmetatable", l_setmetatable}, {"xpcall", l_xpcall}, {NULL, NULL}};
  static const luaL_Reg co[] = {
    {"wrap", l_cowrap}, {"close", l_coclose}, {NULL, NULL}};
  static const luaL_Reg str[] = {{"rep", l_strrep}, {NULL, NULL}};
  static const luaL_Reg tab[] = {
    {"insert", l_tinsert}, {"remove", l_tremove}, {"move", l_tmove}, {NULL, NULL}};

  replace(L, LUA_GNAME, base);
  replace(L, LUA_COLIBNAME, co);
  replace(L, LUA_STRLIBNAME, str);
  replace(L, LUA_TABLIBNAME, tab);
  agents_patterns_install(L);

  /* The files io.stdout and io.stderr have a finalizer a script could swap. */
  if (luaL_getmetatable(L, LUA_FILEHANDLE) == LUA_TTABLE) {
    lua_pushboolean(L, 0);
    lua_setfield(L, -2, "__metatable");
  }
  lua_pop(L, 1);
}
