actor Main
  new create(env: Env) =>
    let a: U8 = 200
    env.out.print((a + 100).string())          // wraps: 44
    let b: I8 = 127
    env.out.print((b + 1).string())            // -128
    env.out.print((I32(-7) / 2).string())      // -3
    env.out.print((I32(-7) % 2).string())      // -1
    env.out.print((I32(-7) %% 2).string())     // 1
    env.out.print((U32(10) / 0).string())      // 0
    env.out.print((U8(1) << 7).string())       // 128
    env.out.print((I32(-16) >> 2).string())    // -4
    env.out.print((U8(0xF0) and 0x3C).string()) // 48
    env.out.print((not U8(0)).string())        // 255
    env.out.print(U64.max_value().string())
    env.out.print(I64.min_value().string())
    env.out.print(U128.max_value().string())
    env.out.print(I32(-1).u8().string())       // 255
    env.out.print(U8(255).i8().string())       // -1
    env.out.print(F64(300.7).u8().string())    // saturates: 255
    env.out.print((F64(1) / 3).string())
    env.out.print((F64(2) / 0).string())
    env.out.print(F64(2).sqrt().string())
    env.out.print(F32(0.1).f64().string())
    env.out.print((7 * 6).string())            // 42 as I64
    env.out.print(F64.pi().string())
    try
      env.out.print((U8(250) +? 10).string())
    else
      env.out.print("overflow")
    end
    env.out.print(U32(10).max(3).string() + " " + U32(10).min(3).string())
    env.out.print(I32(-5).abs().string())
    env.out.print(U32(0x80).clz().string() + " " + U32(8).ctz().string() + " " + U32(7).popcount().string())
    (let r, let o) = U8(200).addc(100)
    env.out.print(r.string() + " " + o.string())
    env.out.print("x".compare("y").string())
    env.out.print(U32(3).compare(2).string())
    env.out.print((10 > 3).string())
    env.out.print(I8(-128).abs().string())
    env.out.print("hello".hash64().string())
    env.out.print(U64(42).hash().string())
    env.out.print((digestof I8(-1)).string())
    // A shift by the width or more, as ponyc compiles it: the amount is
    // clamped to the width less one (a constant one that big doesn't
    // compile, so these come from a function).
    env.out.print((I8(1) << _amount[I8](8)).string() + " " + (U8(1) << _amount[U8](9)).string())
    env.out.print((I8(-128) >> _amount[I8](9)).string() + " " + (U8(255) >> _amount[U8](8)).string())
    env.out.print((I8(1) << _amount[I8](-1)).string() + " " + (U32(5).shl(_amount[U32](40))).string())
    let nan = F64.from_bits(0x7FF8_0000_0000_0000)
    env.out.print((nan == nan).string() + " " + (nan != nan).string() + " " + (nan != 1.5).string() + " " + (F64(1) != 1.5).string())

  fun _amount[A: (Integer[A] val & Real[A] val)](x: A): A => x
