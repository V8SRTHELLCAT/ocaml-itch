(* Big-endian field accessors for ITCH 5.0.

   Offsets are absolute positions in the buffer. These use the compiler's byte-access
   primitives directly so that reading an integer field never boxes an [int32] or
   [int64]: every accessor except [alpha] is allocation-free. *)

external get_uint16_ne : bytes -> int -> int = "%caml_bytes_get16"
external get_int32_ne : bytes -> int -> int32 = "%caml_bytes_get32"
external get_int64_ne : bytes -> int -> int64 = "%caml_bytes_get64"
external swap16 : int -> int = "%bswap16"
external swap32 : int32 -> int32 = "%bswap_int32"
external swap64 : int64 -> int64 = "%bswap_int64"
external int32_to_int : int32 -> int = "%int32_to_int"
external int64_to_int : int64 -> int = "%int64_to_int"

let () = assert (not Sys.big_endian)

let[@inline] char b i = Bytes.get b i
let[@inline] u16 b i = swap16 (get_uint16_ne b i)
let[@inline] u32 b i = int32_to_int (swap32 (get_int32_ne b i)) land 0xFFFF_FFFF

(* 6-byte nanoseconds-since-midnight timestamp. *)
let[@inline] u48 b i = (u16 b i lsl 32) lor u32 b (i + 2)

(* ITCH order refs and match numbers are unsigned 64-bit; in practice they fit in
   OCaml's 63-bit [int]. *)
let[@inline] u64 b i = int64_to_int (swap64 (get_int64_ne b i))

(* Alphanumeric fields are left-justified and padded with spaces. *)
let alpha b i n =
  let stop = ref (i + n) in
  while !stop > i && Char.equal (Bytes.get b (!stop - 1)) ' ' do
    decr stop
  done;
  Bytes.sub_string b i (!stop - i)
