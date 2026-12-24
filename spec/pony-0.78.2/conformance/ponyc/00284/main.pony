class Holder[A: Any #share]
  var data: A
  new create(d: A) => data = d
  fun ref replace(v: A) => data = v

primitive Helper
  fun apply[B: Any #share](h: Holder[B] trn, other: Holder[B] trn) =>
    h.replace(other.data)
