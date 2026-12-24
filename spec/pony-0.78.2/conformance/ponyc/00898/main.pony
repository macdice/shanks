class StringRef
  var str: String ref = String
class StringRefRef
  var strref: StringRef = StringRef
class Foo
  fun apply() =>
    recover
      var local: StringRefRef ref = StringRefRef
      local.strref.str = String
    end