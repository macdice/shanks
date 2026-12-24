// path: iftypeset/3 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    iftype \ x \ this <: this then x end
