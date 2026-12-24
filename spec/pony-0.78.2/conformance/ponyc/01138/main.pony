class Bar
  let _n: U8
  new create(n: U8) =>
    _n = n
actor Main
  new create(env: Env) =>
    let n: U8 val = 42
    let mk: {(): Bar ref^} val = Bar~create(n)