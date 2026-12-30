import Taxis.Sigv4

/-!
# Path segments of outgoing URLs

Several plugins build a URL out of values that come from a payload or a request — an owner and a
repository name, a branch, an issue number, a document id — and send the server's own credentials
along with it. Each such value is meant to be one part of the path. These helpers percent-encode it
and refuse a value that is not what it says it is: one that is empty, is `.` or `..`, or (where a
single segment is meant) contains a `/`, so that it cannot move the request to another path.
-/

namespace Taxis.Http

/-- Whether `part` cannot be one part of a URL path: empty, `.`, `..`, or containing a backslash or
    a control character. -/
private def badPart (part : String) : Bool :=
  part.isEmpty || part == "." || part == ".." ||
    part.any (fun c => c == '\\' || c.toNat < 0x20 || c.toNat == 0x7f)

/-- `s` as a single path segment, percent-encoded. Refused when it contains `/` or is not a usable
    segment at all (`badPart`). `what` names the value in the error. -/
def urlSegment (what s : String) : Except String String :=
  if badPart s || s.any (· == '/') then .error s!"invalid {what}: '{s}'"
  else .ok (Sigv4.uriEncode s)

/-- A path made of `/`-separated parts — a file path in a repository, or a branch whose name has
    slashes in it, where the URL carries them as slashes — each part percent-encoded. Refused when
    any part is not a usable segment (`badPart`), `..` above all. -/
def urlPath (what s : String) : Except String String :=
  let parts := s.splitOn "/"
  if parts.any badPart then .error s!"invalid {what}: '{s}'"
  else .ok ("/".intercalate (parts.map (Sigv4.uriEncode ·)))

/-- A git ref as a single path segment: its slashes encoded as `%2F`, which is how the GitHub REST
    API takes a branch name in a path. Refused as `urlPath` refuses. -/
def urlRef (what s : String) : Except String String := do
  let _ ← urlPath what s
  pure (Sigv4.uriEncode s)

end Taxis.Http
