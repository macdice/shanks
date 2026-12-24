class Holder[A]
  var data: A
  new create(d: A) => data = d
  fun ref replace(v: A) => data = v

primitive Helper
  fun apply[B](h: Holder[B] trn, other: Holder[B] trn) =>
    h.replace(other.data)
