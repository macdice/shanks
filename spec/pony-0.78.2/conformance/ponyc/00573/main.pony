class Foo7c
  fun test(): (U128, Bool) =>
    while true do
      if false then
        (72 * 16, true)
      else
        break (14, true)
      end
    else
      (63 / 12, false)
    end
