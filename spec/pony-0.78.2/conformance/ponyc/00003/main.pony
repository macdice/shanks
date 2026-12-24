class \packed, exhaustive, by_value\ Foo
  fun foo() =>
    try \likely\ bar else None end
    repeat \unlikely\ None until bar end