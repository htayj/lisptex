-- Runs one case in the reference engine and writes its transcript.
local env = os.env
local run = dofile(env.CASE_LIBRARY)
local source = assert(io.open(env.CASE_SOURCE, "rb")):read("a")
local reply = run(source, env.CASE_DIRECTORY)
assert(io.open(env.CASE_OUTPUT, "wb")):write(reply):close()
