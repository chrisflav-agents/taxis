import Taxis.Crypto
import Taxis.Crypto.Base64

/-!
# ECDSA over P-256 with SHA-256 (`ES256`)

Verification of the signature pyle puts on ID tokens by default, over Lean's arbitrary-precision
`Nat`. Points are kept in Jacobian coordinates so that a scalar multiplication costs one field
inversion rather than one per step.

Nothing here needs to be constant-time: verification handles only public values (the key, the
message, the signature). Signing is here for the test suite alone, with a caller-chosen nonce,
and must never be used for anything else.
-/

namespace Taxis.Crypto.P256

/-- The field prime. -/
def p : Nat := 0xffffffff00000001000000000000000000000000ffffffffffffffffffffffff
/-- The curve's `b` coefficient (`a` is `-3`). -/
def b : Nat := 0x5ac635d8aa3a93e7b3ebbd55769886bc651d06b0cc53b0f63bce3c3e27d2604b
/-- The order of the base point. -/
def n : Nat := 0xffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551
def gx : Nat := 0x6b17d1f2e12c4247f8bce6e563a440f277037d812deb33a0f4a13945d898c296
def gy : Nat := 0x4fe342e2fe1a7f9b8ee7eb4a7c0f9e162bce33576b315ececbb6406837bf51f5

/-- A point in Jacobian coordinates `(X, Y, Z)`, standing for `(X/Z², Y/Z³)`; `Z = 0` is the point
    at infinity. -/
structure Jac where
  x : Nat
  y : Nat
  z : Nat

def infinity : Jac := ⟨1, 1, 0⟩

private def fsub (a c : Nat) : Nat := (a + p - c % p) % p

/-- `2P`, for `a = -3` ("dbl-2001-b"). -/
def double (q : Jac) : Jac :=
  if q.z == 0 || q.y == 0 then infinity
  else
    let delta := q.z * q.z % p
    let gamma := q.y * q.y % p
    let beta := q.x * gamma % p
    let alpha := 3 * fsub q.x delta * ((q.x + delta) % p) % p
    let x3 := fsub (alpha * alpha % p) (8 * beta % p)
    let z3 := fsub (fsub ((q.y + q.z) * (q.y + q.z) % p) gamma) delta
    let y3 := fsub (alpha * fsub (4 * beta % p) x3 % p) (8 * (gamma * gamma % p) % p)
    ⟨x3, y3, z3⟩

/-- `P + Q`. -/
def add (p1 p2 : Jac) : Jac :=
  if p1.z == 0 then p2
  else if p2.z == 0 then p1
  else
    let z1z1 := p1.z * p1.z % p
    let z2z2 := p2.z * p2.z % p
    let u1 := p1.x * z2z2 % p
    let u2 := p2.x * z1z1 % p
    let s1 := p1.y * (p2.z * z2z2 % p) % p
    let s2 := p2.y * (p1.z * z1z1 % p) % p
    if u1 == u2 then
      if s1 == s2 then double p1 else infinity
    else
      let h := fsub u2 u1
      let r := fsub s2 s1
      let hh := h * h % p
      let hhh := h * hh % p
      let v := u1 * hh % p
      let x3 := fsub (fsub (r * r % p) hhh) (2 * v % p)
      let y3 := fsub (r * fsub v x3 % p) (s1 * hhh % p)
      let z3 := h * (p1.z * p2.z % p) % p
      ⟨x3, y3, z3⟩

/-- `k·P`, double-and-add from the top bit. -/
def mul (k : Nat) (q : Jac) : Jac := Id.run do
  if k == 0 then return infinity
  let mut acc := infinity
  let mut i := Nat.log2 k + 1
  while i > 0 do
    i := i - 1
    acc := double acc
    if k.testBit i then acc := add acc q
  return acc

/-- The affine coordinates of a point, or `none` for the point at infinity. -/
def toAffine (q : Jac) : Option (Nat × Nat) :=
  if q.z == 0 then none
  else
    let zi := powMod q.z (p - 2) p
    let zi2 := zi * zi % p
    some (q.x * zi2 % p, q.y * (zi2 * zi % p) % p)

def generator : Jac := ⟨gx, gy, 1⟩

/-- Whether `(x, y)` is a point of the curve (and so not the point at infinity, which has no affine
    coordinates). Checked on every public key before it is used: an off-curve point is the
    classic invalid-curve attack. -/
def onCurve (x y : Nat) : Bool :=
  x < p && y < p && (y * y) % p == (x * x % p * x + (p - 3) * x + b) % p

/-- Verify an `ES256` signature: `sig` is `r ‖ s`, 32 bytes each, as JWS writes it (RFC 7518
    §3.4), not DER. -/
def verify (qx qy : Nat) (msg sig : ByteArray) : Bool :=
  if sig.size != 64 || !onCurve qx qy then false
  else
    let r := natOfBytes (sig.extract 0 32)
    let s := natOfBytes (sig.extract 32 64)
    if r == 0 || r ≥ n || s == 0 || s ≥ n then false
    else
      let e := natOfBytes (sha256 msg) % n
      let w := powMod s (n - 2) n
      let u1 := e * w % n
      let u2 := r * w % n
      match toAffine (add (mul u1 generator) (mul u2 ⟨qx, qy, 1⟩)) with
      | none => false
      | some (x, _) => x % n == r

/-- The public point of private scalar `d`. For tests. -/
def publicKey (d : Nat) : Nat × Nat := (toAffine (mul d generator)).getD (0, 0)

/-- Sign `msg` with private scalar `d` and nonce `k`. For tests only: a repeated or predictable
    `k` gives the private key away. -/
def sign (d k : Nat) (msg : ByteArray) : ByteArray :=
  let e := natOfBytes (sha256 msg) % n
  let r := ((toAffine (mul k generator)).map (·.1)).getD 0 % n
  let s := powMod k (n - 2) n * ((e + r * d) % n) % n
  bytesOfNat r 32 ++ bytesOfNat s 32

end Taxis.Crypto.P256
