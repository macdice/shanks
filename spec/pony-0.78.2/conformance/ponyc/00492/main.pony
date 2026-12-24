primitive Test[A: Any #share]
  fun pass(a: A): None => None
  fun apply(): {(A): None} =>
    let that = this
    {(a) => that.pass(a) }