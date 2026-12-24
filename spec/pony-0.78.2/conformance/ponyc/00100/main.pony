class A[T]
  new create(x: T) => None
primitive B[T]
  fun apply(): A[T] =>
    A[this->T](1)
