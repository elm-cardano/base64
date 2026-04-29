# Base64 performance report

Goal: a Base64 implementation in pure Elm that is faster than the existing
community libraries (`danfishgold/base64-bytes`, `truqu/elm-base64`,
`waratuman/elm-coder`, `newlandsvalley/elm-binary-base64`,
`chelovek0v/bbase64`) on V8 / Node.

This report summarizes the approaches we tried and what we learned. The
implementation that won lives in `src/Base64.elm`. The exploration code has
been removed from the bench module; only `ours` and `danfishgold` are left
for direct comparison (the others are not apples-to-apples — different
input types, different payloads) or much slower anyway.


## Final results

All numbers are from `elm-bench` on Node, ns/run, baseline = `ours`.

### Encoding (Bytes -> String)

```
ours_enc_0to32         18144 ns   baseline
danfishgold_enc_0to32  20599 ns   14% slower

ours_enc_16              493 ns   baseline
danfishgold_enc_16       734 ns   49% slower

ours_enc_1024          19299 ns   baseline
danfishgold_enc_1024   24704 ns   28% slower

ours_enc_10k          190233 ns   baseline
danfishgold_enc_10k   242915 ns   28% slower
```

### Decoding (String -> Bytes)

```
ours_dec_16              579 ns   baseline
ours_safe_dec_16         593 ns   3% slower
danfishgold_dec_16       953 ns   65% slower

ours_dec_1024          27105 ns   baseline
ours_safe_dec_1024     27803 ns   3% slower
danfishgold_dec_1024   50688 ns   87% slower
```


## Encoding: what we tried

The encoder is a `Decode.loop` that consumes a `Bytes` and emits a base64
`String`. Every chunk of 3 input bytes becomes 4 output base64 characters.
Two main cost centers:

1. The **loop dispatch** — how many bytes each iteration consumes and how the
   chunk decoder is shaped (`Decode.map3`, `Decode.map5`, etc.).
2. The **alphabet step** — turning a 6-bit integer into a base64 character
   and concatenating it onto the output.

### 1. Loop batching (decoder shape)

The original Elm pattern is a `Decode.loop` that reads 3 bytes per
iteration. This costs one `Decode.loop` step per 3 bytes — for 10k input
that is ~3,300 loop steps.

We explored larger per-iteration chunks in `BenchStr.elm` using a black-box
4-byte element decoder over 10k bytes:

| Strategy | Bytes/iter | Result |
|---|---|---|
| `loop1`  | 4   | baseline |
| `loop5`  | 20  | **fastest** |
| `loop25` | 100 | slower than `loop5` |

`loop5` wins because larger `Decode.map5` chunks amortize the per-iteration
state-passing overhead. `loop25` regresses because:

- the larger chunk decoder is built from `map5` of `map5`, which adds a
  second layer of `Decode.map` allocations per chunk,
- and adding a *third* shape to the dispatch (the 100-byte path) appears to
  pollute V8's inline caches in `_Bytes_decode` / `loopHelp` — a sibling
  benchmark (`loop5`) regresses by ~20% just by having `loop25` defined in
  the same module.

We also benchmarked `acc ++ s` vs. a `List String` accumulator with a final
`String.concat (List.reverse chunks)`:

| Variant | Result |
|---|---|
| `loop5` with `acc ++ s` | **fastest** |
| `loop5_listacc` (List + concat) | 11% slower |
| `loop5_acc_fn` (`Decoder (String -> String)`) | 2% slower |

V8 ConsStrings (deferred-flatten string ropes) make `acc ++ s` essentially
free — `+` allocates an O(1) tree node, not a flat buffer, and flattening
only happens lazily on first read. The `List String` path pays for cons
cells, `List.reverse`, and `String.concat` traversal; the `Decoder
(String -> String)` path adds an `F6` currying penalty (Elm's fast-call
shim only handles `F1..F5`, so a 6-arg lambda goes through curried form).

**Conclusion**: encode with a 60-byte chunk built from a `Decode.map3` of
three `unsignedInt32 BE` (12 bytes per inner block, `map5`-batched into 60).
This is the shape currently in `Base64.elm`:

```elm
decode60Bytes =
    Decode.map5 ... decode12Bytes decode12Bytes decode12Bytes decode12Bytes decode12Bytes

decode12Bytes =
    Decode.map3 decode12Help u32 u32 u32
```

The `encodeLoop` dispatches 60 → 12 → 3 → tail.

### 2. The alphabet step

Inside `decode12Help`, 12 input bytes (read as three `Int32`s) are repacked
into four 24-bit groups and serialized as 16 base64 characters via
`bitsToChars0`. This is the hottest inner code. We tried six variants of
the `Int -> char` mapping.

| Variant | File (during exploration) | 1024 | 10k | Notes |
|---|---|---|---|---|
| Branchy `unsafeToChar`, `String.cons` | `Base64.elm` (initial) | baseline | baseline | 4-way `if/else` on each 6-bit value |
| `Array Char` lookup | `Base64ArrChar.elm` | -32% | -27% | `Array.get` + `Maybe.withDefault` adds cost without removing `String.cons` |
| `Array String` (1-char strings) | `Base64ArrStr.elm` (case-of variant) | +2% | +8% | jump-table `case`, plain `acc ++ s` |
| `String.slice n (n+1) alphabet` | `Base64Slice.elm` | +11% | +16% | best at the time of measurement |
| Flat inline of `decode12Help` | `Base64Inline.elm` | -4% | ±0 | V8 already inlines; manual inlining costs more `String.fromChar` allocations |
| Branchless arithmetic for `Int -> Int` | (sketch) | n/a | n/a | not benched standalone, see below |

Key takeaways:

- **`Array.get` is the wrong hammer.** It walks an Array tree, wraps in
  `Just`, and you still pay for `String.cons` (which is `Char.fromCode +
  string concat`). Pure overhead, no offsetting win — the worst variant
  we tried.
- **Replacing `unsafeToChar` + `String.cons` with a direct `Int -> String`
  step is a real win.** The 1-char strings can be returned directly,
  skipping `Char.fromCode` and the implicit `String.fromChar` inside
  `String.cons`.
- **`String.slice n (n+1) alphabet`** compiles to V8's native
  `String.prototype.slice`, which has a fast path for short slices and may
  share the parent string's buffer. This was the fastest variant before
  later improvements to `Base64.elm`.
- **Manual inlining of `bitsToChars0`** into `decode12Help` (a flat 16-way
  `"" ++ ... ++ ...` chain) gave nothing. V8 already inlines small
  functions; the extra `String.fromChar` allocations cancel the saved
  function frames.

### Branchless `Int -> Int` for the alphabet code

The `Int -> Int` step that turns a 6-bit value into the ASCII code of the
output character uses five disjoint ranges:

```
0..25 -> 65 + n      (A..Z)
26..51 -> 71 + n     (a..z)
52..61 -> n - 4      (0..9)
62 -> 43             (+)
63 -> 47             (/)
```

Since this is `Int -> Int`, there is a closed-form branchless formulation
using arithmetic right-shift masks:

```elm
bitsToCode n =
    let
        ge26 = Bitwise.and 1 (Bitwise.shiftRightBy 31 (25 - n))
        ge52 = Bitwise.and 1 (Bitwise.shiftRightBy 31 (51 - n))
        ge62 = Bitwise.and 1 (Bitwise.shiftRightBy 31 (61 - n))
        ge63 = Bitwise.and 1 (Bitwise.shiftRightBy 31 (62 - n))
    in
    n + 65 + 6 * ge26 - 75 * ge52 - 15 * ge62 + 3 * ge63
```

It was benched and resulted in 10% slower conversion.


## Decoding: structure

The decoder uses `String.foldl` over the input string, accumulating into a
4-byte sliding window of base64 sextets and emitting `Encode.Encoder`s as
each window completes. Final assembly via `Encode.sequence |> Encode.encode`.

This avoided `Bytes.Decode`-side accumulation entirely — the input is a
JS string with O(1) length and `String.foldl` iterates it cheaply, while
the output is built once via the `Encode` API.

The fold step state is a record `{ pos, acc, encoders }` (records compiled
to fixed-shape JS objects play well with V8 hidden classes; switching from
3-tuples to records was a wash on cost and clearer to read).

The `unsafeConvertChar` (the inverse of `bitsToCode`) is kept as a branchy
`if/else`, since base64 input is constrained to the 64-char alphabet plus
padding and the branches are highly predictable.

The end result is ~2× faster than `danfishgold` on both small and large
inputs.


### Safe decoding: fusing validation into the fold

The original `toBytes` validated input by `String.all isValidBase64Char`
*before* running the decode fold — two passes over the string. On 1024-byte
input the safe path was ~32% slower than the unsafe path, and ~17% slower
on 16-byte input.

The fix: a separate fold step `decodeFoldStepSafe` operating on
`{ pos, acc, bad, encoders }`, with a `convertChar` variant that returns
`-1` for invalid chars instead of falling through to `63`. Each step
OR-accumulates `val` into `bad`. If any input char was invalid, `bad`
ends up negative (because `-1 | x = -1` in twos-complement) and `toBytes`
returns `Nothing`. One pass, no separate validation walk.

This closed almost all of the gap: the safe path is now within ~4% of the
unsafe path on both 16-byte and 1024-byte inputs. The unsafe path itself
is unchanged — it still uses the smaller `{ pos, acc, encoders }` record
and the original `unsafeConvertChar` (which falls through to `63`).


### Foldr exploration (rejected)

The fold pushes encoders with `::` in foldl direction, then runs
`List.reverse` before `Encode.sequence`. We tried `String.foldr` to skip
the reverse, in two shapes:

- **Pre-handle the partial tail outside the fold** (`Base64Foldr1`):
  `String.right` + a small `String.foldl` over the 0–3 trailing chars
  produces the partial encoder, then `String.foldr` runs over the
  full-group prefix only. The main fold is simple (no partial branch).
- **Handle the partial inside the fold** (`Base64Foldr2`): seed `shift`
  and `partialBytes` from `strippedLen mod 4`, single `String.foldr`
  over the entire stripped string. After the first emit, `partialBytes`
  is pinned to 3 (full group) for the rest.

Both were slower than the foldl + `List.reverse` baseline. The savings
from skipping `List.reverse` (one pass over a list of ~2 cells per 3
input bytes) were smaller than the costs added: foldr1 paid for an extra
`String.right` slice and a second fold setup; foldr2 paid for a fifth
record field and a 3-way `case` on every emit. Both modules have been
removed.


## V8 / Elm characteristics learned

These shaped most of our decisions:

1. **ConsString ropes are cheap.** `a ++ b` allocates an O(1) tree node and
   does not flatten until something forces it (e.g. `String.length`,
   `String.foldl`, indexing). This is why the `acc ++ chunk` pattern wins
   over `List String` accumulators — the rope is essentially free until
   the very end.

2. **`Maybe` wrapping is not free in hot loops.** `Array.get` returning
   `Maybe a` and a `Maybe.withDefault` unwrap costs more than the array
   indexing itself. For per-character lookups in a 64-element table this
   overhead dominated the savings from removing branches.

3. **`Decode.map5`-shaped chunk decoders amortize loop overhead well**, but
   stacking them (`map5` of `map5`) produces diminishing returns and risks
   IC pollution in `_Bytes_decode` if more than two chunk shapes share
   call sites.

4. **Elm's fast-call optimization caps at `F5` / `A5`.** A `Decoder
   (String -> String)` builder lambda has 6 arguments after `Decode.map5`
   binds five of them, falling back to curried calls.

5. **`case n of 0 -> ...; 1 -> ...; ...`** over dense integer literals
   compiles to a JS `switch`, which V8 lowers to a jump table. This is the
   most "branchless" thing pure Elm offers, and is faster than the chained
   `if/else if` for unpredictable inputs.

6. **`String.slice n (n+1) alphabet`** on a fixed small string is one of
   V8's fast paths and is competitive with — sometimes faster than — a
   `case`-based 1-char-string lookup.


## Layout of the bench module

After cleanup:

- `src/Base64.elm` — the production implementation.
- `src/Bench.elm` — entry points for `elm-bench`, comparing `ours` (both
  `toBytesUnsafe` and `toBytes`) against `danfishgold`.
- `src/Danfishgold/` — vendored copy of `danfishgold/base64-bytes` for the
  head-to-head comparison.

To run the headline benchmarks:

```sh
elm-bench -f Bench.ours_enc_0to32 -f Bench.danfishgold_enc_0to32 "()"
elm-bench -f Bench.ours_enc_1024  -f Bench.danfishgold_enc_1024 "()"
elm-bench -f Bench.ours_enc_10k   -f Bench.danfishgold_enc_10k  "()"
elm-bench -f Bench.ours_dec_16    -f Bench.ours_safe_dec_16   -f Bench.danfishgold_dec_16   "()"
elm-bench -f Bench.ours_dec_1024  -f Bench.ours_safe_dec_1024 -f Bench.danfishgold_dec_1024 "()"
```
