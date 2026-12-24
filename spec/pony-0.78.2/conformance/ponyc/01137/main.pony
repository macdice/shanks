class Wrapper
  let _data: Array[U8]
  new create(data: Array[U8]) =>
    _data = data
actor Main
  new create(env: Env) =>
    let data: Array[U8] ref = Array[U8]
    let mk = Wrapper~create(data)
    let w = mk()