# unicode-backend-cl-unicode

[`unicode-protocol`](https://github.com/egao1980/unicode-protocol) backend over **[cl-unicode](https://github.com/edicl/cl-unicode)**.

Implements `:properties` `:normalize` `:casefold` `:idna` `:script` `:char-name` `:emoji`.

Data: cl-unicode **0.3.1** (Unicode 18.0.0, emoji properties, all NR2 character names, packed property tables). XID_Start, XID_Continue, ID_*, Default_Ignorable_Code_Point: ICU parity over the whole code space. Case mapping: full SpecialCasing + Final_Sigma (ICU root parity). Titlecase: UAX #29 word starts incl. WB3c. IDNA: UTS #46 rev 33 (STD3 rules are a validity check, `:no-std3` turns them off).

IDNA/UTS#46 algorithm lives here (ported from `cl-idna`); Ultralisp **`egao1980/cl-idna` is not modified**. Stack apps should use [`cl-stack-idna`](https://github.com/egao1980/cl-stack-idna).

```lisp
(asdf:load-system "unicode-backend-cl-unicode")
(stack-unicode:idna-name-to-ascii "bücher.de")
```

## License

MIT
