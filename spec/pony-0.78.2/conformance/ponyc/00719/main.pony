trait Printer[A]
  fun double(): Printer[A] =>
    object ref is Printer[A]
      fun apply() => None
    end
  fun apply() => None
