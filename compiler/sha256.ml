let k =
  [|
    0x428a2f98l;
    0x71374491l;
    0xb5c0fbcfl;
    0xe9b5dba5l;
    0x3956c25bl;
    0x59f111f1l;
    0x923f82a4l;
    0xab1c5ed5l;
    0xd807aa98l;
    0x12835b01l;
    0x243185bel;
    0x550c7dc3l;
    0x72be5d74l;
    0x80deb1fel;
    0x9bdc06a7l;
    0xc19bf174l;
    0xe49b69c1l;
    0xefbe4786l;
    0x0fc19dc6l;
    0x240ca1ccl;
    0x2de92c6fl;
    0x4a7484aal;
    0x5cb0a9dcl;
    0x76f988dal;
    0x983e5152l;
    0xa831c66dl;
    0xb00327c8l;
    0xbf597fc7l;
    0xc6e00bf3l;
    0xd5a79147l;
    0x06ca6351l;
    0x14292967l;
    0x27b70a85l;
    0x2e1b2138l;
    0x4d2c6dfcl;
    0x53380d13l;
    0x650a7354l;
    0x766a0abbl;
    0x81c2c92el;
    0x92722c85l;
    0xa2bfe8a1l;
    0xa81a664bl;
    0xc24b8b70l;
    0xc76c51a3l;
    0xd192e819l;
    0xd6990624l;
    0xf40e3585l;
    0x106aa070l;
    0x19a4c116l;
    0x1e376c08l;
    0x2748774cl;
    0x34b0bcb5l;
    0x391c0cb3l;
    0x4ed8aa4al;
    0x5b9cca4fl;
    0x682e6ff3l;
    0x748f82eel;
    0x78a5636fl;
    0x84c87814l;
    0x8cc70208l;
    0x90befffal;
    0xa4506cebl;
    0xbef9a3f7l;
    0xc67178f2l;
  |]

let rotate_right value bits =
  Int32.logor
    (Int32.shift_right_logical value bits)
    (Int32.shift_left value (32 - bits))

let digest data =
  let h =
    [|
      0x6a09e667l;
      0xbb67ae85l;
      0x3c6ef372l;
      0xa54ff53al;
      0x510e527fl;
      0x9b05688cl;
      0x1f83d9abl;
      0x5be0cd19l;
    |]
  in
  let original_length = String.length data in
  let padded_length = (original_length + 9 + 63) / 64 * 64 in
  let padded = Bytes.make padded_length '\000' in
  Bytes.blit_string data 0 padded 0 original_length;
  Bytes.set padded original_length '\128';
  let bit_length = original_length * 8 in
  for offset = 0 to 7 do
    let shift = (7 - offset) * 8 in
    let byte = (bit_length lsr shift) land 0xff in
    Bytes.set padded (padded_length - 8 + offset) (Char.chr byte)
  done;
  let words = Array.make 64 0l in
  for block_offset = 0 to padded_length - 1 do
    if block_offset mod 64 = 0 then (
      let block = block_offset / 64 in
      for index = 0 to 15 do
        let position = (block * 64) + (index * 4) in
        let value =
          Int32.logor
            (Int32.shift_left
               (Int32.of_int (Char.code (Bytes.get padded position)))
               24)
            (Int32.logor
               (Int32.shift_left
                  (Int32.of_int (Char.code (Bytes.get padded (position + 1))))
                  16)
               (Int32.logor
                  (Int32.shift_left
                     (Int32.of_int
                        (Char.code (Bytes.get padded (position + 2))))
                     8)
                  (Int32.of_int (Char.code (Bytes.get padded (position + 3))))))
        in
        words.(index) <- value
      done;
      for index = 16 to 63 do
        let s0 =
          Int32.logxor
            (rotate_right words.(index - 15) 7)
            (Int32.logxor
               (rotate_right words.(index - 15) 18)
               (Int32.shift_right_logical words.(index - 15) 3))
        in
        let s1 =
          Int32.logxor
            (rotate_right words.(index - 2) 17)
            (Int32.logxor
               (rotate_right words.(index - 2) 19)
               (Int32.shift_right_logical words.(index - 2) 10))
        in
        words.(index) <-
          Int32.add
            words.(index - 16)
            (Int32.add s0 (Int32.add words.(index - 7) s1))
      done;
      let a = ref h.(0) in
      let b = ref h.(1) in
      let c = ref h.(2) in
      let d = ref h.(3) in
      let e = ref h.(4) in
      let f = ref h.(5) in
      let g = ref h.(6) in
      let h0 = ref h.(7) in
      for index = 0 to 63 do
        let s1 =
          Int32.logxor (rotate_right !e 6)
            (Int32.logxor (rotate_right !e 11) (rotate_right !e 25))
        in
        let choice =
          Int32.logxor (Int32.logand !e !f) (Int32.logand (Int32.lognot !e) !g)
        in
        let temp1 =
          Int32.add !h0
            (Int32.add s1
               (Int32.add choice (Int32.add k.(index) words.(index))))
        in
        let s0 =
          Int32.logxor (rotate_right !a 2)
            (Int32.logxor (rotate_right !a 13) (rotate_right !a 22))
        in
        let majority =
          Int32.logxor (Int32.logand !a !b)
            (Int32.logxor (Int32.logand !a !c) (Int32.logand !b !c))
        in
        let temp2 = Int32.add s0 majority in
        h0 := !g;
        g := !f;
        f := !e;
        e := Int32.add !d temp1;
        d := !c;
        c := !b;
        b := !a;
        a := Int32.add temp1 temp2
      done;
      h.(0) <- Int32.add h.(0) !a;
      h.(1) <- Int32.add h.(1) !b;
      h.(2) <- Int32.add h.(2) !c;
      h.(3) <- Int32.add h.(3) !d;
      h.(4) <- Int32.add h.(4) !e;
      h.(5) <- Int32.add h.(5) !f;
      h.(6) <- Int32.add h.(6) !g;
      h.(7) <- Int32.add h.(7) !h0)
  done;
  let output = Buffer.create 32 in
  Array.iter
    (fun word ->
      Buffer.add_char output
        (Char.chr
           (Int32.to_int
              (Int32.logand (Int32.shift_right_logical word 24) 0xffl)));
      Buffer.add_char output
        (Char.chr
           (Int32.to_int
              (Int32.logand (Int32.shift_right_logical word 16) 0xffl)));
      Buffer.add_char output
        (Char.chr
           (Int32.to_int
              (Int32.logand (Int32.shift_right_logical word 8) 0xffl)));
      Buffer.add_char output (Char.chr (Int32.to_int (Int32.logand word 0xffl))))
    h;
  Buffer.contents output

let hex data =
  let output = Buffer.create 64 in
  String.iter
    (fun byte ->
      Buffer.add_string output (Printf.sprintf "%02x" (Char.code byte)))
    (digest data);
  Buffer.contents output

let sha256_hex = hex
