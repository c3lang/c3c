# std::math::decimal: prototype notes for review

Branch `decimal`. Files:
- `lib/std/math/decimal.c3`: the module
- `test/unit/stdlib/math/decimal.c3`: 25 tests
- `releasenotes.md`: one line

## The type

```c3
alias Money = Decimal{10, 2};          // -9999999999.99 ..= 9999999999.99
Money price = decimal::parse("19.99")!;
Money total = price.mul_int(3)! + decimal::from_int(5)!;        // 64.97
Decimal{1, 4} rate = decimal::parse("0.25")!;
Money vat = total.mul(rate, HALF_EVEN)!;                        // 16.24
Money[3] parts;
total.split(&parts);                                            // 21.66, 21.66, 21.65
```

- **Parameters:** `Decimal{INT_DIGITS, FRAC_DIGITS}` is a generic struct with value parameters.
  - The contract requires each digit count to be at least 0, and the total to be 1 to 38.
  - A bad instantiation gives the contract message, e.g. "A Decimal holds 1 to 38 digits in total".
- **Storage:** the single field is `raw`, the value times 10^FRAC_DIGITS. Its type, `Raw`, is `long` for up to 18 digits in total and `int128` for 19–38.
- **Range:** symmetric, |raw| <= 10^(INT+FRAC) - 1.
  - Negation and `abs` never overflow.
  - There is no -0 and no `long::min` special case.
- **Constants:** `decimal::ZERO`, `MAX` and `MIN`, inferred from the left-hand side.
- **Equality and ordering:** `==`, `<` (and so `<=` etc.), `compare_to` and `hash` compare `raw` only, since the scale is part of the type.

## API

| | |
|---|---|
| construct | `decimal::from_int(int128)`, `from_raw(int128)`, `parse(String)` (exact), `parse_rounded(String, DecimalRounding)`. All return `Decimal?` and take their generic parameters from the left-hand side. |
| check | `is_valid()` (for values written to `raw` directly), `is_zero`, `is_negative`, `sign`, `frac_digits()`, `int_digits()` |
| add/sub | `add`, `sub` → `Decimal?`; `wrapping_add/sub`; `sat_add/sub`; `+ - += -=` panic on overflow; unary `-`, `neg`, `abs` |
| by integer | `mul_int(int128)` → `Decimal?` (exact); `wrapping_mul_int`, `sat_mul_int`; `div_int(int128, DecimalRounding)` |
| by decimal | `mul(other, mode)` and `div(other, mode)`: `other` is any Decimal type and the result has the type of `self`. `mul_to($Target, other, mode)` and `div_to($Target, other, mode)` give a result of any Decimal type, rounded once. `wrapping_mul` / `sat_mul(other, mode)`. |
| convert | `rescale($Target, mode)`; `round_to(int digits, mode)` (runtime digit count, same type); `round_to_step(step, mode)` (cash rounding, e.g. 0.05); `to_int(mode)` → `Raw?` |
| split | `allocate(long[] ratios, Decimal[] out)` → `void?` (largest remainder); `split(Decimal[] out)` |
| format | `to_format` (Printable, `%s`); `to_string(allocator)`; `tto_string()`; `to_buffer(char[FORMAT_MAX_LEN]*)` without allocation |

**Faults:**
- `math::OVERFLOW` is reused from the parent module.
- `decimal::INEXACT` means the mode was `EXACT` and a digit would be lost.
- `decimal::DIVISION_BY_ZERO` (also raised by `allocate` when every ratio is zero).
- `decimal::MALFORMED_DECIMAL`.
- OVERFLOW takes precedence over INEXACT everywhere. Parse reports syntax errors first.

**`DecimalRounding` modes:**
- `TO_ZERO`, `AWAY_FROM_ZERO`, `CEILING`, `FLOOR`
- `HALF_EVEN`, `HALF_AWAY_FROM_ZERO`, `HALF_TO_ZERO`, `HALF_CEILING`, `HALF_FLOOR`
- `EXACT`

The names state the direction, because "HALF_UP" means different things in different libraries. The enum is called `DecimalRounding` because `std::math` already has a float `RoundingMode`, and the two clashed in user code that imports both.

## Implementation notes

- **Sign-magnitude:** all arithmetic is sign-magnitude in `uint128`, so the sum of two 38-digit values (about 2·10^38, more than int128 max) can't overflow.
- **mul/div kernels:** every mul/div/rescale goes through `mul_scaled(a, b, shift)` or `div_scaled(a, b, shift)`, i.e. `round(a·b·10^shift)` or `round(a·10^shift / b)`.
  - Intermediates use a private 256-bit `Wide` type. 10^76 fits.
  - When the numerator doesn't fit in 256 bits, the result is provably out of range, so that case is OVERFLOW, not a false failure.
- **Division paths:**
  - native `uint128` when both operands fit;
  - limb-wise short division when the divisor is below 2^64 (covers 10^k up to 10^19);
  - otherwise bit-serial.
- **Rounding:** `round_up` compares the remainder r with d − r, never 2r.
  - Parse encodes the dropped digits as r/20: twice the first dropped digit, plus 1 if any later digit is non-zero. So an input of any length rounds correctly in O(n).
- **Wrapping:** modular over the 2·10^N − 1 values of the range, so `MAX + unit == MIN`, the same way two's complement wraps. This is a ring and associative.
  - I first designed it as an odometer: drop the high digits and keep the sign. Both reviewers showed it isn't associative: for {3,0}, (999+1)−1 ≠ 999+(1−1).
  - `wrapping_mul` rounds first, then wraps.
- **allocate:**
  - Each part is the floor of |total|·r/Σr, computed in 256 bits with Σr in `uint128`.
  - The leftover units go to the largest remainders, ties to the lowest index. This uses a `tmem` index sort.
  - Every part gets the sign of the total. Zero ratios always get zero.
  - A negative ratio is `abort` (not `assert`), so release builds can't index out of bounds.

## Verification

- **Unit tests:** 25 tests, passing at -O0 and -O3. They cover every rounding mode on ±x.5, ±x.4 and ±x.6, sticky digits, the 38-digit edges ({38,0} and {0,38}), all faults and their precedence, the wide division paths, the double-rounding example, and allocate edge cases.
- **Full unit suite:** `compile-test unit -O1 -D SLOW_TESTS -D RUN_PROCESS_TESTS` gives 2258/2258.
- **Differential fuzz:** not committed; it lives in my scratchpad.
  - A Python generator using exact `Fraction` arithmetic emits C3 test files covering 15 type shapes and every operation and mode.
  - 18 seeds × 2500 = 45,000 cases match after the fixes.
  - It found two real bugs:
    1. Parsing a 39-digit integer part into `{38, x}` overflowed `uint128` before the range check. Fixed by counting significant digits.
    2. The fault for a result that is both out of range and inexact depended on the code path. Fixed by giving OVERFLOW precedence.
  - The harness was checked with a deliberately corrupted expectation, which it caught.
- **Speed (-O3, M-series):**

  | operation | time |
  |---|---|
  | `long` add | about 4 ns |
  | `long` mul | about 10 ns |
  | `long` div_int | about 11 ns |
  | format + parse | about 19 ns |
  | 38-digit mul/div (256-bit path) | about 250 ns |

  The 256-bit path is dominated by `__udivti3`. Knuth D with 64-bit limbs would be the next step if it matters.

## Review feedback and what I did with it

**Adopted:**
- `sat_*` names, matching the integer `sat_add`.
- `MALFORMED_DECIMAL`, matching string.c3.
- `compare_to`, which the sort/compare builtins look for.
- Target-typed `mul_to` / `div_to`: line price {8,4} × qty {6,3} → Money is rounded once. `mul` followed by `rescale` double-rounds: 0.0165 × 0.300 gives 0.01 instead of 0.00.
- Modular wrapping.
- `round_to_step` for cash rounding.
- `is_valid`.
- Explicit handling of 38-digit headroom.
- `to_buffer` without allocation.
- Non-tie rows in the rounding docs.
- `abort` on a negative ratio.

**Kept, against reviewer advice, because they're your spec or your answers last night:**
- `{INT_DIGITS, FRAC_DIGITS}` rather than SQL's `{precision, scale}`. Note `NUMERIC(10,2)` is `Decimal{8,2}`.
- `add` returns an optional while `+` panics. The reviewer noted that in BigInt and DateTime, `add` is the operator's infallible twin.
- The `allocate` name, which a reviewer said clashes with allocator vocabulary.
- `DIVISION_BY_ZERO` as a fault rather than a contract.
- The required rounding mode, with no default.
- No `*` and `/` operators.
- Wrapping variants exist at all. Both reviewers said they have no use for money.

## Open questions for you

1. **Public helper.** `Decimal.finish_from` is a public method that only exists so `mul_to` / `div_to` / `rescale` can build a `$Target`.
   - Inside a generic, `finish(...)` and even `decimal::finish(...)` bind to the current instance and ignore the `$Target?` on the left-hand side.
   - Methods can't be `@private` (the attribute is ignored with a warning).
   - If the compiler let LHS inference pick another instance of the same generic, or allowed private methods, this could go away.
2. **Inference outside the generic.** The LHS inference of `decimal::parse_rounded(...)` fails inside *another* generic function ("initialized in a generic context that didn't match its definition"), so there you must write `parse_rounded{I, F}`. Is that intended?
3. **Width/padding:** `%10s` on a Decimal goes through `Formatter.print`. I didn't check whether width is honoured.
4. **Not done:**
   - exponents in parse (BigDecimal emits "1E+3");
   - fused `mul_div(b, c)`, for interest and FX. It can't be exact within 256 bits for every input;
   - `sum(Decimal[])` with a wide accumulator;
   - `min` / `max` / `clamp`;
   - `allocate` by Decimal ratios or in a coarser unit;
   - `overflowing_*` variants;
   - locale formatting.
5. **Naming:** the operator method names `add_op` / `sub_op` / `add_assign_op` / `sub_assign_op` are placeholders.
