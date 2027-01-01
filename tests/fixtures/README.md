# Test fixtures

## Unicode data files

Copies of Unicode 18.0.0 files, unchanged. © Unicode, Inc.; each file names its terms of use in its header: <https://www.unicode.org/terms_of_use.html>.

| File | Unicode's name | SHA-256 |
|---|---|---|
| `GraphemeBreakTest-18.0.0.txt` | `ucd/auxiliary/GraphemeBreakTest.txt` | `b0cf047ee94485bbdc846de2b902f5f8a815f6b674f9d04223cddadd91c9df31` |
| `WordBreakTest-18.0.0.txt` | `ucd/auxiliary/WordBreakTest.txt` | `3dd70c071781276067c680d87303f60434adce7b067bd063194af374edad86a5` |
| `IdnaTestV2-18.0.0.txt` | `idna/IdnaTestV2.txt` | `0236b75c5b20dfd857b3b5cf75509887959d6ab00d6c7bda9b7dc3df518c1fde` |

The two break tests were not downloaded: they are `tests/data/GraphemeBreakTest.txt` and `tests/data/WordBreakTest.txt` of a clone of [sbcl/sbcl](https://github.com/sbcl/sbcl) (local commit `e4e0ecbb8119c6bec79d4317cee63467271bc7ac`, files tracked and unmodified, blobs `75196cefa5ad20776d7737fc9f3a37c53c87c231` and `8d734a2690b9f06018e02b0b4f165acc4d0d2853`), copied byte for byte on 2027-01-01. The published originals are under <https://www.unicode.org/Public/18.0.0/>.

## The rest

`*.sexp` are answers of ICU, or rows of the UCD, frozen by the `gen-*.lisp` next to them.
