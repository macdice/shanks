actor A
  be m(a: A) => None
actor Main
  new create(env: Env) =>
    test(A, A)
  be test(a1: A, a2: A) =>
    a1.m(a2)
    a2.m(a1)