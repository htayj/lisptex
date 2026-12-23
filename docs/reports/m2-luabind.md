# Report: m2-luabind

## What Exists

- `lisptex-lua.asd`: ASDF system `lisptex-lua` (depends on `cffi`) and test system `lisptex-lua/tests` (depends on `lisptex-lua`, `parachute`, `check-it`).
- `src/lua/` (package `lisptex.lua`):
  - `package.lisp`: package definition and exports.
  - `conditions.lisp`: condition hierarchy (`lua-condition`, `lua-syntax-error`, `lua-runtime-error`, `lua-memory-error`, `lua-gc-error`, `lua-handler-error`, `lua-file-error`, `lua-argument-error`, `lua-state-closed-error`, `lua-raise-error`) plus `lua-error` / `lua-raise`.
  - `ffi.lisp`: CFFI loader for `liblua 5.3` (auto-discovers `LISPTEX_LUA_LIB`, `LD_LIBRARY_PATH`, and `PATH`-relative `../lib` in addition to system defaults), Lua 5.3 constants, exact 64-bit ABI types (`lua-integer` `:int64`, `lua-number` `:double`, `lua-kcontext` `:intptr`, `lua-size-t` `:size`), and raw C bindings.
  - `state.lisp`: `lua-state` / `state-core` lifecycle, O(1) array-backed `handle-table` with 32-bit generation counters and free-list reuse, thread-safe state registry with `LUA_RIDX_MAINTHREAD` fallback for Lua coroutines, `lua_atpanic` handler, safe `__gc` callback (`%lua-userdata-gc-cb`), traceback C callback (`%lua-traceback-cb`), and per-state internal Lua helpers (works with both `:open-libs t` and `:open-libs nil`).
  - `stack.lisp`: typed stack manipulation, type predicates, `with-lua-stack-guard`, push/access primitives (preserving embedded NULs, UTF-8, raw binary octets, strict 64-bit integer range check, non-mutating `lua-to-string`), raw table/metatable ops, and protected metamethod-aware table/global/operator helpers (fast raw path for plain tables; `lua_pcall` path when metatables exist so metamethod errors never `longjmp` across Lisp frames).
  - `registry.lisp`: managed `lua-ref-object` registry references (`lua-ref`, `lua-unref`, `lua-push-ref`, `with-lua-ref`) with cross-state and use-after-release validation, plus raw integer ref helpers.
  - `callbacks.lisp`: single CFFI callback trampoline (`%lisp-callback-dispatch`) paired with a cached pure-Lua error wrapper and GC'd callback-handle upvalue userdata. Lisp conditions are returned as `(false, err)` cleanly out of Lisp and raised in Lua via `error(err, 2)`, and raw non-local exits (`throw` / `return-from`) are intercepted in `unwind-protect` — guaranteeing no Lisp unwinding through C frames and no Lua `longjmp` through Lisp frames.
  - `convert.lisp`: recursive Lisp <-> Lua conversion (`lua-push-lisp`, `lua-to-lisp`) with cycle detection, lossless `nil` / `t` / `:false` / `(signed-byte 64)` / `double-float` / UTF-8 `string` / `(unsigned-byte 8)` octet-vector / `hash-table` / `vector` / managed userdata mapping, plus `lua-wrap-lisp-function` and `lua-push-lisp-function`.
  - `userdata.lisp`: 16-byte tagged userdata header (`magic`, `state-id`, `handle-id`, `generation`) backed by the per-state handle table, safe non-overridable `__gc` release + optional `:finalizer`, `lua-register-metatable`, declarative `define-lua-metatable`, `install-lua-metatable`, `lua-push-userdata`, `lua-check-userdata`, `lua-test-userdata`, `lua-userdata-object`, `lua-userdata-valid-p`.
  - `eval.lisp`: `lua-load-string`, `lua-load-bytes` (supports Lua bytecode), `lua-load-file`, `lua-pcall` (with structured message + `luaL_traceback` capture and guaranteed stack cleanup), `lua-eval`, `lua-do-string`, `lua-do-file`, `lua-call-global`, `lua-call-ref`.
  - `library.lisp`: declarative `define-lua-library` macro (supporting `:function`, `:state-function`, `:raw-function`, `:constant`, `:metamethod`, `:state-metamethod`, `:raw-metamethod`, recursive `:subtable`, `:metatable`, `:global`, and `:package-loaded` / `require` registration), `install-lua-library`, and programmatic `lua-register-library`.
- `tests/lua/` (package `lisptex.lua.tests`):
  - `generators.lisp`: structured `check-it` tree generators for values, byte vectors, nested error-injection action ASTs, and GC workloads.
  - `properties.lisp`: shrinking property tests (`prop-lisp-value-roundtrip`, `prop-bytes-roundtrip`, `prop-error-injection-stack-depth`, `prop-gc-stress`).
  - `unit-tests.lisp`: unit tests covering lifecycle, `:open-libs nil`, multi-state isolation, stack API, non-UTF-8 binary strings, tracebacks, coroutines, non-local `throw` interception, protected metamethod errors, userdata metatables & manual double-`__gc`, `define-lua-library` (`mocktex` with virtual `count` subtable & `require`), registry refs, cyclic tables, file & bytecode loading, cross-state rejection, and 5,250-object / 2,000-closure GC stress.

## Exported API (`lisptex.lua`)

- **Constants**: `+lua-version-num+`, `+lua-multret+`, `+lua-registryindex+`, `+lua-ridx-mainthread+`, `+lua-ridx-globals+`, status codes (`+lua-ok+` .. `+lua-errfile+`), type tags (`+lua-tnone+` .. `+lua-tthread+`), GC ops (`+lua-gcstop+` .. `+lua-gcisrunning+`), `+lua-noref+`, `+lua-refnil+`.
- **Conditions**: `lua-condition` (`lua-condition-state`, `lua-condition-status`, `lua-condition-message`, `lua-condition-traceback`, `lua-condition-error-object`), `lua-syntax-error`, `lua-runtime-error`, `lua-memory-error`, `lua-gc-error`, `lua-handler-error`, `lua-file-error`, `lua-argument-error`, `lua-state-closed-error`, `lua-raise-error`, `lua-error`, `lua-raise`.
- **Lifecycle & GC**: `lua-state`, `lua-state-p`, `lua-state-ptr`, `lua-state-open-p`, `make-lua-state`, `close-lua-state`, `with-lua-state`, `lua-version`, `lua-gc`, `lua-collect-garbage`, `lua-handle-count`.
- **Stack & Types**: `lua-get-top`, `lua-set-top`, `lua-pop`, `lua-push-value`, `lua-rotate`, `lua-copy`, `lua-insert`, `lua-remove`, `lua-replace`, `lua-abs-index`, `lua-check-stack`, `with-lua-stack-guard`, `lua-type`, `lua-type-code`, `lua-type-name`, `lua-nil-p`, `lua-boolean-p`, `lua-number-p`, `lua-integer-p`, `lua-string-p`, `lua-table-p`, `lua-function-p`, `lua-userdata-p`, `lua-lightuserdata-p`, `lua-thread-p`, `lua-none-p`, `lua-none-or-nil-p`.
- **Push / Access / Tables**: `lua-push-nil`, `lua-push-boolean`, `lua-push-integer`, `lua-push-number`, `lua-push-string`, `lua-push-bytes`, `lua-push-lightuserdata`, `lua-push-global-table`, `lua-create-table`, `lua-new-table`, `lua-to-boolean`, `lua-to-integer`, `lua-to-number`, `lua-to-string`, `lua-to-bytes`, `lua-to-pointer`, `lua-raw-len`, `lua-raw-get`, `lua-raw-set`, `lua-raw-get-i`, `lua-raw-set-i`, `lua-get-table`, `lua-set-table`, `lua-get-field`, `lua-set-field`, `lua-get-i`, `lua-set-i`, `lua-get-global`, `lua-set-global`, `lua-next`, `lua-get-metatable`, `lua-set-metatable`, `lua-get-uservalue`, `lua-set-uservalue`, `lua-raw-equal-p`, `lua-equal-p`, `lua-less-than-p`, `lua-len`.
- **Registry Refs**: `lua-ref-object`, `lua-ref-p`, `lua-ref-id`, `lua-ref-valid-p`, `lua-ref`, `lua-unref`, `lua-push-ref`, `with-lua-ref`, `lua-raw-ref`, `lua-raw-unref`, `lua-push-raw-ref`.
- **Conversion & Callbacks**: `lua-push-lisp`, `lua-to-lisp`, `lua-push-function`, `lua-push-lisp-function`, `lua-register-function`, `lua-wrap-lisp-function`.
- **Userdata**: `lua-register-metatable`, `define-lua-metatable`, `install-lua-metatable`, `lua-push-userdata`, `lua-check-userdata`, `lua-test-userdata`, `lua-userdata-object`, `lua-userdata-valid-p`.
- **Chunks & Calls**: `lua-load-string`, `lua-load-bytes`, `lua-load-file`, `lua-pcall`, `lua-eval`, `lua-do-string`, `lua-do-file`, `lua-call-global`, `lua-call-ref`.
- **Libraries**: `define-lua-library`, `install-lua-library`, `lua-register-library`.

## Test Command & Real Output

Environment used: project `flake.nix` dev shell via `nix develop` (SBCL 2.6.8, Lua 5.3.6, CFFI, Parachute 1.5.0, check-it 0.1.0).

Command:
```sh
agent-job -- nix develop -c sbcl --non-interactive --eval '(require :asdf)' --eval '(asdf:test-system "lisptex-lua")'
```

Output (summary tail; all 4 property suites + 12 unit test suites passed with zero compiler warnings in `lisptex-lua` and `lisptex-lua/tests`):
```text
        ？   LISPTEX.LUA.TESTS::PROP-LISP-VALUE-ROUNDTRIP
  0.039 ✔   LISPTEX.LUA.TESTS::PROP-LISP-VALUE-ROUNDTRIP
        ？   LISPTEX.LUA.TESTS::PROP-BYTES-ROUNDTRIP
  0.004 ✔   LISPTEX.LUA.TESTS::PROP-BYTES-ROUNDTRIP
        ？   LISPTEX.LUA.TESTS::PROP-ERROR-INJECTION-STACK-DEPTH
  0.014 ✔   LISPTEX.LUA.TESTS::PROP-ERROR-INJECTION-STACK-DEPTH
        ？   LISPTEX.LUA.TESTS::PROP-GC-STRESS
  0.011 ✔   LISPTEX.LUA.TESTS::PROP-GC-STRESS
...
  0.017 ✔   LISPTEX.LUA.TESTS::TEST-REGISTRY-REFERENCES-AND-CYCLES
  0.010 ✔   LISPTEX.LUA.TESTS::TEST-FILE-AND-BYTECODE-LOADING
  0.018 ✔   LISPTEX.LUA.TESTS::TEST-CROSS-STATE-AND-EDGE-CASES
  0.014 ✔   LISPTEX.LUA.TESTS::TEST-HEAVY-GC-STRESS
  0.251 ✔ LISPTEX.LUA.TESTS::LISPTEX-LUA-SUITE

;; Summary:
Passed:   147
Failed:     0
Skipped:    0
```

## Known Gaps

- **Memory-allocation (`m`) errors on raw C push functions**: Under genuine OS out-of-memory conditions, Lua C API functions annotated `m` (`lua_pushlstring`, `lua_createtable`, `lua_newuserdata`, `lua_rawset`) can invoke `lua_atpanic` if called outside `lua_pcall`. All metamethod-capable (`e`) APIs and all Lisp callbacks are strictly protected against `longjmp`-through-Lisp and Lisp-unwind-through-C.
- **Lisp-initiated coroutine yielding**: Calling Lisp callbacks *from* a Lua coroutine works cleanly (using the coroutine's stack via `LUA_RIDX_MAINTHREAD` fallback), but yielding *across* a Lisp callback frame (`lua_yieldk` with C continuations) is not exposed because LuaTeX libraries do not yield from C callbacks.
- **Lua 5.3 unary metamethod arity**: Per Lua 5.3 §2.4, `__len`, `__unm`, and `__bnot` pass the operand twice (`mm(op, op)`). High-level `:metamethod` handlers forward Lua's exact argument list, so Lisp lambdas for those metamethods should accept `(&optional unused)`.
- **UTF-8 codec**: String/octet encoding currently uses `sb-ext:string-to-octets` / `sb-ext:octets-to-string` (matching the SBCL target in `docs/ROADMAP.md`).
