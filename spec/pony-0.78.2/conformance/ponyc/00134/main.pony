class Bad
  var _s: String iso
  new iso create(s: String iso) =>
    _s = consume s
  fun ref take(): String iso^ =>
    match _s
    | let s': String iso => consume s'
    end