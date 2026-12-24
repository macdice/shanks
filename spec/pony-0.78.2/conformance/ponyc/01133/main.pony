class Bar
  new create() => None
actor Main
  new create(env: Env) =>
    let mk: {(): Bar ref^} val = Bar~create()