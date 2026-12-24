type U is (Bool | C)
class C
  fun apply(): (I32, U) =>
    (0, false)
actor Main
  new create(env: Env) =>
    C()