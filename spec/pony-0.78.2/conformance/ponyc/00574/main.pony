class Foo8c
  fun test(): (None | (U128, Bool)) =>
    while true do
      if false then
        (72 * 16, true)
      else
        break
      end
    else
      (63 / 12, false)
    end
