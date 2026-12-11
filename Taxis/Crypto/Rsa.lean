import Taxis.Crypto
import Taxis.Crypto.Base64

/-!
# RSASSA-PKCS1-v1_5 with SHA-256 (`RS256`)

Verification of the signature most OpenID providers put on their ID tokens (Google signs with
nothing else), over Lean's arbitrary-precision `Nat`, which the runtime backs with GMP.

The signature is checked by *building* the encoded message the signer must have produced and
comparing the two byte strings whole, as RFC 8017 §8.2.2 specifies, rather than parsing the
recovered block. Parsing is where the well-known forgeries against small public exponents live
(a lax parser that accepts trailing garbage after the digest), and comparing leaves nothing to
parse.

Signing is here only for the test suite, which mints ID tokens with a test key pair.
-/

namespace Taxis.Crypto

/-- An RSA public key: modulus and public exponent. -/
structure RsaPublicKey where
  n : Nat
  e : Nat
deriving Repr, BEq

/-- The smallest modulus accepted, in bits. NIST has disallowed anything shorter since 2013, and
    no provider still publishes one. -/
def rsaMinBits : Nat := 2048

/-- Whether a key is one we are prepared to verify against: a modulus of at least
    `rsaMinBits` bits and an odd exponent of at least 3. -/
def RsaPublicKey.acceptable (k : RsaPublicKey) : Bool :=
  Nat.log2 k.n + 1 ≥ rsaMinBits && k.e ≥ 3 && k.e % 2 == 1 && k.e < k.n

/-- The DER `DigestInfo` prefix for SHA-256 (RFC 8017 §9.2, note 1). -/
private def sha256DigestInfo : ByteArray :=
  ⟨#[0x30, 0x31, 0x30, 0x0d, 0x06, 0x09, 0x60, 0x86, 0x48, 0x01, 0x65, 0x03, 0x04, 0x02, 0x01,
     0x05, 0x00, 0x04, 0x20]⟩

/-- EMSA-PKCS1-v1_5 encoding of `msg` for a `k`-byte modulus: `00 01 FF… 00 DigestInfo H`. -/
def emsaPkcs1v15Sha256 (msg : ByteArray) (k : Nat) : Option ByteArray :=
  let t := sha256DigestInfo ++ sha256 msg
  if k < t.size + 11 then none
  else
    let ps := ByteArray.mk (Array.replicate (k - t.size - 3) 0xff)
    some (ByteArray.mk #[0x00, 0x01] ++ ps ++ ByteArray.mk #[0x00] ++ t)

/-- Verify an `RS256` signature over `msg`. -/
def rsaVerifySha256 (key : RsaPublicKey) (msg sig : ByteArray) : Bool :=
  let k := byteLength key.n
  if !key.acceptable || sig.size != k then false
  else
    let s := natOfBytes sig
    if s ≥ key.n then false
    else match emsaPkcs1v15Sha256 msg k with
      | none => false
      | some expected => bytesOfNat (powMod s key.e key.n) k == expected

/-- Sign `msg` with private exponent `d` under modulus `n`. For tests. -/
def rsaSignSha256 (n d : Nat) (msg : ByteArray) : ByteArray :=
  let k := byteLength n
  match emsaPkcs1v15Sha256 msg k with
  | none => ByteArray.empty
  | some em => bytesOfNat (powMod (natOfBytes em) d n) k

end Taxis.Crypto
