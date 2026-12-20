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
    env.out.print((U8(1) << 9).string())       // 0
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
