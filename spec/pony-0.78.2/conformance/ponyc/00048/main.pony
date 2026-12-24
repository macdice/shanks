actor Main
  new create(env: Env) =>
    var foo: (U64, String) = (42, "foo")
    foo._2 = "bar"