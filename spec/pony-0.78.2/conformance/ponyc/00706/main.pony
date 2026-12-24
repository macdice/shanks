class Helper
  fun allocates(): String => String

class C
  fun \noalloc\ go(h: Helper): String =>
    h.allocates()

actor Main
  new create(env: Env) =>
    C.go(Helper)