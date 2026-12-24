// path: elseiftype/3 annotate present
actor Main
  new create(env: Env) =>
    let x: None = None
    iftype this <: this then x elseif \ x \ this <: this then x end
