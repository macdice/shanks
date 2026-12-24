type R is (None | Array[R] val)
primitive Probe
  fun take(x: R val): None => None
actor Main
  new create(env: Env) =>
    let r: R val = recover val None end
    Probe.take(r)