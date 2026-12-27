# messagepack-protocol

CLOS **MessagePack** encode/decode for [cl-stack](https://github.com/egao1980/cl-stack). Same Lisp mapping as [`json-protocol`](https://github.com/egao1980/json-protocol), plus `bin` and `ext`. Implements [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) `:messagepack` and `:msgpack`.

OCI **0.2.2** — `ghcr.io/egao1980/cl-systems/messagepack-protocol:0.2.2`

```lisp
(asdf:load-system "messagepack-protocol")   ; nick stack-messagepack; registers :messagepack / :msgpack

(stack-messagepack:encode 42)
(serdes-protocol:encode ht :format :msgpack)
(serdes-protocol:format-media-type :messagepack)   ; "application/msgpack"
```

`:null` → MessagePack nil (`0xc0`); Lisp `nil` → false (`0xc2`). Timestamp ext type `-1` decodes to `msgpack-timestamp`; seconds are signed (timestamp 96 before 1970 and from 2^34 s on).

Floats work on every Lisp since 0.2.1 (SBCL only before), with infinities, `-0.0`, subnormals and NaN payloads kept.

## Untrusted input

- `decode` refuses arrays and maps nested deeper than `:max-depth` (default `*messagepack-max-depth*`, 512; `nil`: no limit) with `messagepack-parse-limit-error`. Its `use-value` restart puts a value in place of the too-deep item and goes on.
- A declared length (str, bin, ext, array, map) is checked against the bytes left before anything is allocated.
- Text goes through encoding-protocol (0.2.2, #11): ABCL reads and writes characters past U+FFFF, and a string with no UTF-8 form (half a surrogate pair) is a `messagepack-encode-error`.
- Every malformed input is a `messagepack-parse-error`; for invalid UTF-8 `messagepack-error-cause` holds the original condition.

```lisp
(handler-bind ((stack-msgpack:messagepack-parse-limit-error
                 (lambda (c) (use-value :too-deep c))))
  (stack-msgpack:decode octets :max-depth 64))
```

## License

MIT — see [LICENSE](LICENSE).
