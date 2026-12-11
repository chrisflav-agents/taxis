/-!
# Base64

Both alphabets OpenID Connect needs: base64url without padding (RFC 4648 §5), which is what every
part of a JWT, a JWK's numbers and a PKCE challenge are written in, and standard base64 with
padding, which is what HTTP Basic authentication of a client at a token endpoint takes.

Decoding is strict about the alphabet and the length, and accepts no padding: a JWT carries none,
and a token that does is not one a provider issued.
-/

namespace Taxis.Crypto

private def stdAlphabet : Array Char :=
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray

private def urlAlphabet : Array Char :=
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_".toList.toArray

private def encodeWith (alphabet : Array Char) (pad : Bool) (bytes : ByteArray) : String := Id.run do
  let mut out := ""
  let mut i := 0
  while i + 3 ≤ bytes.size do
    let n := (bytes[i]!.toNat <<< 16) ||| (bytes[i+1]!.toNat <<< 8) ||| bytes[i+2]!.toNat
    out := out.push alphabet[(n >>> 18) &&& 63]! |>.push alphabet[(n >>> 12) &&& 63]!
      |>.push alphabet[(n >>> 6) &&& 63]! |>.push alphabet[n &&& 63]!
    i := i + 3
  let rest := bytes.size - i
  if rest == 1 then
    let n := bytes[i]!.toNat <<< 16
    out := out.push alphabet[(n >>> 18) &&& 63]! |>.push alphabet[(n >>> 12) &&& 63]!
    if pad then out := out ++ "=="
  else if rest == 2 then
    let n := (bytes[i]!.toNat <<< 16) ||| (bytes[i+1]!.toNat <<< 8)
    out := out.push alphabet[(n >>> 18) &&& 63]! |>.push alphabet[(n >>> 12) &&& 63]!
      |>.push alphabet[(n >>> 6) &&& 63]!
    if pad then out := out ++ "="
  return out

/-- Standard base64 with padding. -/
def base64Encode (bytes : ByteArray) : String := encodeWith stdAlphabet true bytes

/-- Base64url without padding. -/
def base64UrlEncode (bytes : ByteArray) : String := encodeWith urlAlphabet false bytes

private def urlValue (c : Char) : Option Nat :=
  if 'A' ≤ c && c ≤ 'Z' then some (c.toNat - 'A'.toNat)
  else if 'a' ≤ c && c ≤ 'z' then some (c.toNat - 'a'.toNat + 26)
  else if '0' ≤ c && c ≤ '9' then some (c.toNat - '0'.toNat + 52)
  else if c == '-' then some 62
  else if c == '_' then some 63
  else none

/-- Decode unpadded base64url. `none` for a character outside the alphabet (padding included), a
    length no encoding produces, or a final character with bits set below the last whole byte: those
    bits are zero in the one canonical encoding of the bytes, and accepting other spellings would
    let one signature be written several ways. -/
def base64UrlDecode? (s : String) : Option ByteArray := do
  let cs := s.toList.toArray
  if cs.size % 4 == 1 then none
  let mut out := ByteArray.empty
  let mut acc := 0
  let mut bits := 0
  for c in cs do
    let v ← urlValue c
    acc := ((acc <<< 6) ||| v) &&& 0xffffff
    bits := bits + 6
    if bits ≥ 8 then
      bits := bits - 8
      out := out.push (UInt8.ofNat ((acc >>> bits) &&& 0xff))
  if acc &&& ((1 <<< bits) - 1) != 0 then none
  return out

/-- Decode unpadded base64url into UTF-8 text. -/
def base64UrlDecodeString? (s : String) : Option String := do
  String.fromUTF8? (← base64UrlDecode? s)

/-- The unsigned big-endian integer a byte string spells. -/
def natOfBytes (bytes : ByteArray) : Nat :=
  bytes.foldl (fun acc b => acc * 256 + b.toNat) 0

/-- `n` as exactly `len` big-endian bytes, the high bytes beyond `len` dropped. -/
def bytesOfNat (n : Nat) (len : Nat) : ByteArray := Id.run do
  let mut out := ByteArray.mk (Array.replicate len 0)
  let mut m := n
  for i in [0:len] do
    out := out.set! (len - 1 - i) (UInt8.ofNat (m % 256))
    m := m / 256
  return out

/-- How many bytes `n` takes, big-endian, without leading zeros. -/
def byteLength (n : Nat) : Nat := (Nat.log2 n + 8) / 8

/-- `b ^ e mod m`, by square-and-multiply. -/
def powMod (b e m : Nat) : Nat := Id.run do
  if m == 1 then return 0
  let mut result := 1
  let mut base := b % m
  let mut exp := e
  while exp > 0 do
    if exp % 2 == 1 then result := result * base % m
    base := base * base % m
    exp := exp / 2
  return result

end Taxis.Crypto
