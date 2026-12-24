class StringRef
  var str: String ref = String
  fun apply() =>
    recover
      let str': String ref = String
      this.str = str'
    end