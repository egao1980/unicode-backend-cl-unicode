# unicode-backend-cl-unicode

[`unicode-protocol`](https://github.com/egao1980/unicode-protocol) backend over **[cl-unicode](https://github.com/edicl/cl-unicode)**.

Implements `:properties` `:normalize` `:casefold` `:idna` `:script` `:char-name` `:emoji` `:joining-type` `:breaks` (grapheme clusters and words).

Property values are keywords of the long name, hyphenated as in unicode-backend-sbcl: `(script #x1400)` → `:canadian-aboriginal`, `(unicode-block #\A)` → `:basic-latin`, Word_Break `:single-quote` (0.3.x: `:canadian_aboriginal`, `:|BASIC LATIN|`, `:single_quote`).

Data: cl-unicode **0.3.6** (Unicode 18.0.0, emoji properties, all NR2 character names, packed property tables). XID_Start, XID_Continue, ID_*, Default_Ignorable_Code_Point: ICU parity over the whole code space. Simple upcase / downcase / titlecase / casefold match UCD 18.0.0 over every scalar value (simple casefold uses only C/S entries). East_Asian_Width is answered from EastAsianWidth.txt. Unknown properties signal `unicode-unsupported` with capability `:properties`. Case mapping: full SpecialCasing + Final_Sigma (ICU root parity). Titlecase: UAX #29 word starts incl. WB3c. IDNA: UTS #46 by [`cl-idna`](https://github.com/egao1980/cl-idna) 0.2.0; all 6396 lines of IdnaTestV2.txt 18.0.0 agree (toUnicode, toAsciiN, toAsciiT).

IDNA options in 0.6.0 match the protocol's ICU defaults. Pass `:options '(:std3 :check-bidi :check-contextj)` to enable the three checks that used to run by default. `:transitional` and `:verify-dns-length` remain opt-in. The portable backend still accepts `:no-check-hyphens` for compatibility. Errors signal `unicode-idna-error`; restarts `continue` (the UTS #46 result despite the errors) and `use-value`. `idna-map` is UTS #46 step 1, as the ICU backends answer it: a disallowed code point signals `unicode-idna-error`, and with `:std3` so does ASCII other than a-z, 0-9, `-` and `.` in the result; `continue` keeps the code point.

```lisp
(asdf:load-system "unicode-backend-cl-unicode")
(stack-unicode:idna-name-to-ascii "bücher.de")
```

Joining_Type (0.7.0): `(joining-type #x628)` → `:d` (unicode-protocol 0.3.0, capability `:joining-type`), from DerivedJoiningType.txt 18.0.0.

## Breaks (0.8.0)

```lisp
(unicode-protocol:map-breaks (lambda (start end) (print (list start end)))
                             "can't 👨‍👩‍👧" :kind :word)   ; (0 5) (5 6) (6 11) on SBCL
```

`:grapheme` (extended grapheme clusters: emoji ZWJ sequences, flags, Indic conjuncts by the Unicode 18 rule GB9c) and `:word`, from UAX #29 at Unicode 18.0.0. Every line of GraphemeBreakTest.txt (853) and WordBreakTest.txt (1944) passes. `:line` and `:sentence` signal `unicode-unsupported`; `(backend-break-kinds backend)` (unicode-protocol 0.4.0) answers `(:grapheme :word)`.

Against the ICU backend (ICU 79): grapheme clusters are the same on 40000 random strings. Words are the same except in Han, Hiragana, Katakana, Hangul and the scripts of South East Asia, where ICU cuts with its dictionaries and this backend follows the rules of UAX #29 alone.

The boundaries are computed when the iterator gets its text, in one pass. `(int-property c :grapheme-cluster-break)` and `:indic-conjunct-break` are new; `:word-break` of an unassigned code point is `:other` (it was `nil`).

## Choosing a backend (0.5.0)

Loading registers this backend with unicode-protocol 0.2.0: tier `:pure-lisp` (3rd, last resort): chosen only when neither ICU nor the implementation's tables are loaded. The protocol picks among registered backends by tier, whatever the load order; `(use-cl-unicode-backend)` sets this one explicitly. Consumers depend on `cl-stack-unicode` rather than on a backend.

## License

MIT
