module Assertion = Assertion
module Json = Json
module Lifecycle = Lifecycle
module Random = Random

(** Whether the SDK's output goes anywhere. It's [false] outside Antithesis unless
    [ANTITHESIS_SDK_LOCAL_OUTPUT] is set, and also if the output file can't be opened.
    When it's [false], assertions, guidance and events do nothing. Callers can check it
    to skip computing conditions and details; [ppx_antithesis] does this for every site
    it expands. *)
let enabled = Raw.Writer.enabled

(** Internals exposed for this library's own tests. Not part of the supported API. *)
module Private = struct
  module Raw = Raw
end
