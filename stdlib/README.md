# Pia shipped libraries

These modules are ordinary checked Pia source, not compiler builtins. Local modules with the same name always take precedence.

```pia
from std_list import map, range, sum
from std_string import pad_left, words
from std_math import clamp, gcd
from std_option import unwrap_or
from std_result import unwrap_or as result_unwrap

def inc(value: int) -> int:
    return value + 1

def main() -> unit:
    print(sum(map(inc, range(0, 5))))
    print(pad_left("7", 3, "0"))
    print(words("hello pia"))
    print(clamp(99, 0, 10))
    print(gcd(84, 30))
    print(unwrap_or(Some(4), 0))
    print(result_unwrap(Ok(4), 0))
```

| Module | Contents |
| --- | --- |
| `std_list` | checked generic map/filter/reverse/append/flatten/any/every/find/take/drop/zip/contains/unique; `int` range/sum/product/max_value/min_value; string utilities in `std_string` are separate |
| `std_string` | repeat/pad_left/pad_right/center/truncate/slice/capitalize/lines/words/is_empty/word_count/quote/trim/lower/upper/starts_with/ends_with/replace/split/join |
| `std_path` | lexical paths over `std_string`: join/basename/dirname/extension/is_absolute/normalize/is_within (`normalize`/`is_within` are lexical only — no symlink/IO resolution) |
| `std_math` | abs/min/max/clamp/sign/pow/factorial/gcd/is_even/is_odd/sum_squares |
| `std_option` | checked generic `option[T]` is_some/is_none/unwrap_or/map/filter/flatten/or_else |
| `std_result` | checked generic `result[T,E]` is_ok/is_err/unwrap_or/map/map_err/flatten/ok/err |

User-defined **generic functions + records + enums** are supported. `std_list`, `std_option`, `std_result` expose checked generic APIs where no typeclass constraints are required; `sum`, `product`, `max_value`, `min_value`, `range`, integer `std_math` remain type-specific. String handling is byte-length preserving but these convenience operations are not full Unicode text processing.

## Resolution

Imports check the importing directory first, then `PIA_STDLIB`, repository `stdlib`, executable-relative `stdlib`, installed `share/pia`, `share/pia/stdlib`, `/usr/local/share/pia*`, `/usr/share/pia*`. Set `PIA_STDLIB` explicitly when embedding Pia.

```bash
export PIA_STDLIB=/path/to/pia/stdlib
```

Package builds can run `dune install`; shipped libraries are installed under `share/pia`.
