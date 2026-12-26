module Chacha20 = struct
  let encrypt = Chacha20_simd.encrypt

  module Scalar = struct
    let encrypt = Chacha20.Scalar_unboxed.encrypt
  end

  module Vanilla = struct
    let encrypt = Chacha20.Vanilla.encrypt
  end
end
