// path: iftypeguardorext/5/1 rule iftypeguardsingle
actor Main
  new create(env: Env) =>
    let x: None = None
    object fun m ( ) iftype this <: this or this <: this or this <: this end
