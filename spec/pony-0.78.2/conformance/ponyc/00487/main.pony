primitive X
primitive Y
primitive Z
type Fn is {iso(X, Y): Z} iso
class Test[A: Any val]
  fun apply(): Fn =>
    if true then
      ifdef linux then
        {(_, _) => Z }
      elseif osx then
        {(_, _) => Z }
      else
        iftype A <: X then
          {(_, _) => Z }
        elseif A <: Y then
          {(_, _) => Z }
        elseif A <: Z then
          {(_, _) => Z }
        else
          {(_, _) => Z }
        end
      end
    else
      while false do
        if false then break {(_, _) => Z } end
        match true
        | true => {(_, _) => Z }
        | false =>
          repeat
            if false then break {(_, _) => Z } end
            {(_, _) => Z }
          until true else {(_, _) => Z } end
        end
      else
        try error else {(_, _) => Z } end
      end
    end