class StringRef
  var str: String = String
class Foo
  fun apply() =>
    var nonlocal: StringRef ref = StringRef
    recover
      nonlocal.str = String
    end