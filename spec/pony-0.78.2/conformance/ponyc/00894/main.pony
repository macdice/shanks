class Foo
  fun apply() =>
    var nonlocal: String ref = String
    recover
      nonlocal = String
    end