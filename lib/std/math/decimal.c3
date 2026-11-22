// Copyright (c) 2026 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the MIT license
// a copy of which can be found in the LICENSE_STDLIB file.
<*
 Fixed-point decimal numbers for money and other values that need exact decimal fractions.

 `Decimal{INT_DIGITS, FRAC_DIGITS}` has exactly FRAC_DIGITS digits after the decimal point and
 at most INT_DIGITS before it. `Decimal{3, 2}` holds -999.99 to 999.99. The value is stored as
 a scaled integer in `raw` (12.34 is stored as 1234): a `long` for up to 18 digits in total, an
 `int128` for up to 38.

 The range is symmetric, so negation never overflows. Operations that leave the range return
 `math::OVERFLOW`, which takes precedence over INEXACT when a result is both. Operations that
 need rounding take a `DecimalRounding` mode, and intermediates are computed exactly (up to 256 bits)
 so that a result is rounded only once. Parsing and formatting are exact and never go through
 floating point.

 ```
 alias Money = Decimal{10, 2};
 Money price = decimal::parse("19.99")!;
 Money total = price.mul_int(3)! + decimal::from_int(5)!;   // 64.97
 Decimal{1, 4} rate = decimal::parse("0.25")!;
 Money vat = total.mul(rate, HALF_EVEN)!;                    // 16.24
 Money[3] parts;
 total.split(&parts);                                        // 21.66, 21.66, 21.65
 ```
*>
module std::math::decimal;
import std::io, std::math, std::sort;

excuse { DIVISION_BY_ZERO, INEXACT, MALFORMED_DECIMAL }

<*
 How a result is rounded when it has more fraction digits than the target.
 The examples round to whole numbers.
*>
enum DecimalRounding
{
	<* Truncate: 2.7 -> 2, -2.7 -> -2 *>
	TO_ZERO,
	<* 2.1 -> 3, -2.1 -> -3 *>
	AWAY_FROM_ZERO,
	<* Toward positive infinity: 2.1 -> 3, -2.7 -> -2 *>
	CEILING,
	<* Toward negative infinity: 2.7 -> 2, -2.1 -> -3 *>
	FLOOR,
	<* Nearest, ties to even ("banker's rounding"): 2.5 -> 2, 3.5 -> 4, -2.5 -> -2 *>
	HALF_EVEN,
	<* Nearest, ties away from zero ("Java HALF_UP"): 2.5 -> 3, -2.5 -> -3 *>
	HALF_AWAY_FROM_ZERO,
	<* Nearest, ties toward zero ("Java HALF_DOWN"): 2.5 -> 2, -2.5 -> -2 *>
	HALF_TO_ZERO,
	<* Nearest, ties toward positive infinity: 2.5 -> 3, -2.5 -> -2 *>
	HALF_CEILING,
	<* Nearest, ties toward negative infinity: 2.5 -> 2, -2.5 -> -3 *>
	HALF_FLOOR,
	<* No rounding allowed: fails with INEXACT if any non-zero digit would be dropped *>
	EXACT,
}

<*
 @require INT_DIGITS >= 0 && FRAC_DIGITS >= 0 : "Digit counts must not be negative"
 @require INT_DIGITS + FRAC_DIGITS >= 1 && INT_DIGITS + FRAC_DIGITS <= 38 : "A Decimal holds 1 to 38 digits in total"
*>
struct Decimal (Printable) <INT_DIGITS, FRAC_DIGITS>
{
	<* The value times 10^FRAC_DIGITS. Writing it directly bypasses the range check, see `is_valid`. *>
	Raw raw;
}

<* The storage type of a Decimal: `long` for up to 18 digits, otherwise `int128`. *>
alias Raw <INT_DIGITS, FRAC_DIGITS> = $Typefrom(INT_DIGITS + FRAC_DIGITS <= 18 ? long::typeid : int128::typeid);

const uint128 LIMIT <INT_DIGITS, FRAC_DIGITS> @private = POW10[INT_DIGITS + FRAC_DIGITS];
const uint128 UNIT <INT_DIGITS, FRAC_DIGITS> @private = POW10[FRAC_DIGITS];

const Decimal ZERO <INT_DIGITS, FRAC_DIGITS> = { 0 };
<* The largest value, e.g. 999.99 for Decimal{3, 2} *>
const Decimal MAX <INT_DIGITS, FRAC_DIGITS> = { (Raw)(LIMIT - 1) };
<* The smallest value, e.g. -999.99 for Decimal{3, 2} *>
const Decimal MIN <INT_DIGITS, FRAC_DIGITS> = { -(Raw)(LIMIT - 1) };

<*
 Create a Decimal from an integer.

 @return? math::OVERFLOW
*>
fn Decimal? from_int(int128 value) <INT_DIGITS, FRAC_DIGITS>
{
	bool negative = value < 0;
	return finish(negative, mul128(abs128(value), UNIT))!;
}

<*
 Create a Decimal from its scaled integer representation, e.g. 1234 is 12.34 for Decimal{3, 2}.

 @return? math::OVERFLOW
*>
fn Decimal? from_raw(int128 raw) <INT_DIGITS, FRAC_DIGITS>
{
	return finish(raw < 0, wide(abs128(raw)))!;
}

<*
 Parse a decimal string exactly: an optional sign, at least one digit, and optionally a '.'
 followed by at least one digit. No whitespace, exponent, separator or leading '.' is accepted.
 Fraction digits beyond FRAC_DIGITS must be zeros.

 @return? MALFORMED_DECIMAL, math::OVERFLOW, INEXACT
*>
fn Decimal? parse(String s) <INT_DIGITS, FRAC_DIGITS> => parse_rounded(s, EXACT)!;

<*
 Parse a decimal string like `parse`, rounding extra fraction digits with the given mode.
 Syntax errors are reported before range errors, and range errors before INEXACT.

 @return? MALFORMED_DECIMAL, math::OVERFLOW, INEXACT
*>
fn Decimal? parse_rounded(String s, DecimalRounding mode) <INT_DIGITS, FRAC_DIGITS>
{
	sz len = s.len;
	sz i = 0;
	bool negative = false;
	if (len > 0 && (s[0] == '-' || s[0] == '+'))
	{
		negative = s[0] == '-';
		i++;
	}
	sz int_start = i;
	while (i < len && s[i].is_digit()) i++;
	sz int_end = i;
	if (int_end == int_start) return MALFORMED_DECIMAL~;
	sz frac_start = i;
	sz frac_end = i;
	if (i < len)
	{
		if (s[i] != '.') return MALFORMED_DECIMAL~;
		frac_start = ++i;
		while (i < len && s[i].is_digit()) i++;
		frac_end = i;
		if (frac_end == frac_start || i != len) return MALFORMED_DECIMAL~;
	}
	uint128 mag = 0;
	int significant = 0;
	for (sz j = int_start; j < int_end; j++)
	{
		uint128 digit = (uint128)(s[j] - '0');
		if (mag == 0 && digit == 0) continue;
		if (++significant > INT_DIGITS) return math::OVERFLOW~;
		mag = mag * 10 + digit;
	}
	for (sz j = 0; j < FRAC_DIGITS; j++)
	{
		sz pos = frac_start + j;
		mag = mag * 10 + (pos < frac_end ? (uint128)(s[pos] - '0') : 0);
	}
	sz dropped = frac_start + FRAC_DIGITS;
	if (dropped < frac_end)
	{
		// Encode the dropped digits as a fraction r/d of one unit, with d = 20: the first
		// dropped digit counts twice and any later non-zero digit adds one, which keeps
		// ties, below-half and above-half apart.
		uint128 r = (uint128)(s[dropped] - '0') * 2;
		for (sz j = dropped + 1; j < frac_end; j++)
		{
			if (s[j] != '0')
			{
				r++;
				break;
			}
		}
		if (mode == EXACT && r != 0) return finish(negative, wide(mag), true)!;
		if (round_up(mode, negative, (mag & 1) != 0, wide(r), wide(20))) mag++;
	}
	return finish(negative, wide(mag))!;
}

<*
 Return true if `raw` is in range. Use it to check values written to `raw` directly,
 e.g. after deserialization.
*>
fn bool Decimal.is_valid(self) => abs128(self.raw) < LIMIT;

<* The number of fraction digits of this type *>
macro int Decimal.frac_digits(self) => FRAC_DIGITS;
<* The maximum number of integer digits of this type *>
macro int Decimal.int_digits(self) => INT_DIGITS;

fn bool Decimal.is_zero(self) => self.raw == 0;
fn bool Decimal.is_negative(self) => self.raw < 0;
<* Returns -1, 0 or 1 *>
fn int Decimal.sign(self) => self.raw < 0 ? -1 : (int)(self.raw > 0);
fn Decimal Decimal.abs(self) => { self.raw < 0 ? -self.raw : self.raw };
fn Decimal Decimal.neg(self) @operator(-) => { -self.raw };

fn bool Decimal.equals(self, Decimal other) @operator(==) => self.raw == other.raw;
fn bool Decimal.less(self, Decimal other) @operator(<) => self.raw < other.raw;
<* Returns -1, 0 or 1 *>
fn int Decimal.compare_to(self, Decimal other) => self.raw < other.raw ? -1 : (int)(self.raw > other.raw);
fn uint Decimal.hash(self) => self.raw.hash();

<*
 Add, failing on overflow. `+` does the same but panics on overflow.

 @return? math::OVERFLOW
*>
fn Decimal? Decimal.add(self, Decimal other)
{
	bool negative;
	uint128 mag = add_signed(self.raw, other.raw, &negative);
	return finish(negative, wide(mag))!;
}

<*
 Subtract, failing on overflow. `-` does the same but panics on overflow.

 @return? math::OVERFLOW
*>
fn Decimal? Decimal.sub(self, Decimal other)
{
	bool negative;
	uint128 mag = add_signed(self.raw, -(int128)other.raw, &negative);
	return finish(negative, wide(mag))!;
}

<* Add, wrapping around modulo the size of the range (see `wrapping_mul`). *>
fn Decimal Decimal.wrapping_add(self, Decimal other)
{
	bool negative;
	uint128 mag = add_signed(self.raw, other.raw, &negative);
	return finish_wrapping(negative, wide(mag));
}

<* Subtract, wrapping around modulo the size of the range (see `wrapping_mul`). *>
fn Decimal Decimal.wrapping_sub(self, Decimal other)
{
	bool negative;
	uint128 mag = add_signed(self.raw, -(int128)other.raw, &negative);
	return finish_wrapping(negative, wide(mag));
}

<* Add, clamping the result to MIN..MAX. *>
fn Decimal Decimal.sat_add(self, Decimal other)
{
	bool negative;
	uint128 mag = add_signed(self.raw, other.raw, &negative);
	return finish_saturating(negative, wide(mag));
}

<* Subtract, clamping the result to MIN..MAX. *>
fn Decimal Decimal.sat_sub(self, Decimal other)
{
	bool negative;
	uint128 mag = add_signed(self.raw, -(int128)other.raw, &negative);
	return finish_saturating(negative, wide(mag));
}

fn Decimal Decimal.add_op(self, Decimal other) @operator(+) => self.add(other)!!;
fn Decimal Decimal.sub_op(self, Decimal other) @operator(-) => self.sub(other)!!;
fn void Decimal.add_assign_op(&self, Decimal other) @operator(+=) => *self = self.add(other)!!;
fn void Decimal.sub_assign_op(&self, Decimal other) @operator(-=) => *self = self.sub(other)!!;

<*
 Multiply by an integer. This is exact, so no rounding mode is needed.

 @return? math::OVERFLOW
*>
fn Decimal? Decimal.mul_int(self, int128 n)
{
	bool negative = (self.raw < 0) != (n < 0);
	return finish(negative, mul128(abs128(self.raw), abs128(n)))!;
}

<* Multiply by an integer, wrapping around modulo the size of the range (see `wrapping_mul`). *>
fn Decimal Decimal.wrapping_mul_int(self, int128 n)
{
	bool negative = (self.raw < 0) != (n < 0);
	return finish_wrapping(negative, mul128(abs128(self.raw), abs128(n)));
}

<* Multiply by an integer, clamping the result to MIN..MAX. *>
fn Decimal Decimal.sat_mul_int(self, int128 n)
{
	bool negative = (self.raw < 0) != (n < 0);
	return finish_saturating(negative, mul128(abs128(self.raw), abs128(n)));
}

<*
 Divide by an integer, rounding with the given mode. This can't overflow.

 @return? INEXACT, DIVISION_BY_ZERO
*>
fn Decimal? Decimal.div_int(self, int128 n, DecimalRounding mode)
{
	if (n == 0) return DIVISION_BY_ZERO~;
	bool negative = (self.raw < 0) != (n < 0);
	bool inexact;
	Wide q = round_div(negative, wide(abs128(self.raw)), wide(abs128(n)), mode, &inexact);
	return finish(negative, q, inexact)!;
}

<*
 Multiply by a Decimal of any type, giving a result of this type, rounded once with the given mode.

 @require $Typeof(other)::is_generic(Decimal) : "Expected a Decimal"
 @return? math::OVERFLOW, INEXACT
*>
macro Decimal? Decimal.mul(self, other, DecimalRounding mode) => self.mul_to(Decimal, other, mode);

<*
 Multiply by a Decimal of any type, giving a result of type $Target, rounded once with the given mode.
 `price.mul_to(Money, quantity, HALF_EVEN)` avoids the double rounding of a multiplication followed
 by a rescale.

 @require $Target::is_generic(Decimal) : "Expected a Decimal target type"
 @require $Typeof(other)::is_generic(Decimal) : "Expected a Decimal"
 @return? math::OVERFLOW, INEXACT
*>
macro Decimal.mul_to(self, $Target, other, DecimalRounding mode)
{
	bool negative = (self.raw < 0) != (other.raw < 0);
	int shift = (($Target){}).frac_digits() - FRAC_DIGITS - other.frac_digits();
	bool inexact;
	Wide mag = mul_scaled(negative, abs128(self.raw), abs128(other.raw), shift, mode, &inexact)!;
	return (($Target){}).finish_from(negative, mag, inexact);
}

<*
 Multiply like `mul`, then wrap the rounded result around modulo the size of the range: the values
 MIN..MAX form a ring of 2 * 10^(INT_DIGITS + FRAC_DIGITS) - 1 elements, so MAX + 0.01 = MIN for
 Decimal{3, 2}, just as two's complement integers wrap.

 @require $Typeof(other)::is_generic(Decimal) : "Expected a Decimal"
 @require mode != EXACT : "Wrapping operations can't fail"
*>
macro Decimal Decimal.wrapping_mul(self, other, DecimalRounding mode)
{
	bool negative = (self.raw < 0) != (other.raw < 0);
	return finish_wrapping(negative, mul_scaled(negative, abs128(self.raw), abs128(other.raw), -other.frac_digits(), mode, &&(bool){})!!);
}

<*
 Multiply like `mul`, clamping the result to MIN..MAX.

 @require $Typeof(other)::is_generic(Decimal) : "Expected a Decimal"
 @require mode != EXACT : "Saturating operations can't fail"
*>
macro Decimal Decimal.sat_mul(self, other, DecimalRounding mode)
{
	bool negative = (self.raw < 0) != (other.raw < 0);
	return finish_saturating(negative, mul_scaled(negative, abs128(self.raw), abs128(other.raw), -other.frac_digits(), mode, &&(bool){})!!);
}

<*
 Divide by a Decimal of any type, giving a result of this type, rounded once with the given mode.

 @require $Typeof(other)::is_generic(Decimal) : "Expected a Decimal"
 @return? math::OVERFLOW, INEXACT, DIVISION_BY_ZERO
*>
macro Decimal? Decimal.div(self, other, DecimalRounding mode) => self.div_to(Decimal, other, mode);

<*
 Divide by a Decimal of any type, giving a result of type $Target, rounded once with the given mode.
 Use it to get more fraction digits than this type has, e.g. for a ratio of two amounts.

 @require $Target::is_generic(Decimal) : "Expected a Decimal target type"
 @require $Typeof(other)::is_generic(Decimal) : "Expected a Decimal"
 @return? math::OVERFLOW, INEXACT, DIVISION_BY_ZERO
*>
macro Decimal.div_to(self, $Target, other, DecimalRounding mode)
{
	bool negative = (self.raw < 0) != (other.raw < 0);
	int shift = (($Target){}).frac_digits() - FRAC_DIGITS + other.frac_digits();
	bool inexact;
	Wide mag = div_scaled(negative, abs128(self.raw), abs128(other.raw), shift, mode, &inexact)!;
	return (($Target){}).finish_from(negative, mag, inexact);
}

<*
 Convert to another Decimal type, rounding with the given mode if it has fewer fraction digits.
 Use EXACT to convert without rounding.

 @require $Target::is_generic(Decimal) : "Expected a Decimal target type"
 @return? math::OVERFLOW, INEXACT
*>
macro Decimal.rescale(self, $Target, DecimalRounding mode)
{
	bool negative = self.raw < 0;
	int shift = (($Target){}).frac_digits() - FRAC_DIGITS;
	bool inexact;
	Wide mag = mul_scaled(negative, abs128(self.raw), 1, shift, mode, &inexact)!;
	return (($Target){}).finish_from(negative, mag, inexact);
}

<*
 Round to `digits` fraction digits, keeping the type: 12.345 rounded to 1 digit is 12.300.
 Use it when the number of digits is only known at runtime, e.g. per currency.

 @require digits >= 0 && digits <= FRAC_DIGITS : "Expected 0 to FRAC_DIGITS digits"
 @return? math::OVERFLOW, INEXACT
*>
fn Decimal? Decimal.round_to(self, int digits, DecimalRounding mode)
{
	bool negative = self.raw < 0;
	uint128 step = POW10[FRAC_DIGITS - digits];
	bool inexact;
	Wide steps = round_div(negative, wide(abs128(self.raw)), wide(step), mode, &inexact);
	return finish(negative, mul128(steps.lo, step), inexact)!;
}

<*
 Round to a multiple of `step`, e.g. to 0.05 for cash. The sign of `step` is ignored.

 @return? math::OVERFLOW, INEXACT, DIVISION_BY_ZERO
*>
fn Decimal? Decimal.round_to_step(self, Decimal step, DecimalRounding mode)
{
	if (step.raw == 0) return DIVISION_BY_ZERO~;
	bool negative = self.raw < 0;
	uint128 step_mag = abs128(step.raw);
	bool inexact;
	Wide steps = round_div(negative, wide(abs128(self.raw)), wide(step_mag), mode, &inexact);
	return finish(negative, mul128(steps.lo, step_mag), inexact)!;
}

<*
 Round to an integer with the given mode. This can only fail with INEXACT.

 @return? INEXACT
*>
fn Raw? Decimal.to_int(self, DecimalRounding mode)
{
	bool negative = self.raw < 0;
	bool inexact;
	Raw value = (Raw)round_div(negative, wide(abs128(self.raw)), wide(UNIT), mode, &inexact).lo;
	if (inexact) return INEXACT~;
	return negative ? -value : value;
}

<*
 Split this amount into parts proportional to `ratios` that add up to exactly this amount.
 Each part is first rounded toward zero, then the units left over go one each to the parts with
 the largest remainders, ties going to the lowest index (the largest remainder method). Zero ratios
 always get zero, and every part has the sign of the amount, so allocating -x gives the negated
 parts of x.

 @param ratios : "Non-negative weights"
 @param out : "Receives the parts"
 @require ratios.len == out.len : "Need one output per ratio"
 @require ratios.len > 0 : "Need at least one ratio"
 @return? DIVISION_BY_ZERO : "If all ratios are zero"
*>
fn void? Decimal.allocate(self, long[] ratios, Decimal[] out)
{
	uint128 ratio_sum = 0;
	foreach (r : ratios)
	{
		if (r < 0) abort("Negative ratio %d passed to allocate", r);
		ratio_sum += (uint128)r;
	}
	if (ratio_sum == 0) return DIVISION_BY_ZERO~;
	bool negative = self.raw < 0;
	uint128 total = abs128(self.raw);
	uint128 assigned = 0;
	@pool()
	{
		AllocationRemainder[] remainders = mem::temp_array(AllocationRemainder, ratios.len);
		foreach (i, r : ratios)
		{
			Wide rem;
			Wide q = divmod(mul128(total, (uint128)r), wide(ratio_sum), &rem);
			assigned += q.lo;
			Raw part = (Raw)q.lo;
			out[i].raw = negative ? -part : part;
			remainders[i] = { rem.lo, i };
		}
		uint128 left = total - assigned;
		if (left > 0)
		{
			sort::quicksort(remainders, &compare_remainders);
			for (sz i = 0; i < (sz)left; i++)
			{
				out[remainders[i].index].raw += negative ? -1 : 1;
			}
		}
	};
}

<*
 Split this amount into `out.len` parts that differ by at most one unit and add up to exactly this
 amount. The larger parts come first.

 @param [out] out : "Receives the parts"
 @require out.len > 0 : "Need at least one part"
*>
fn void Decimal.split(self, Decimal[] out)
{
	bool negative = self.raw < 0;
	uint128 total = abs128(self.raw);
	uint128 count = (uint128)out.len;
	Raw part = (Raw)(total / count);
	sz left = (sz)(total % count);
	foreach (i, &p : out)
	{
		Raw value = i < left ? part + 1 : part;
		p.raw = negative ? -value : value;
	}
}

<*
 Format into `buffer` without allocating, returning the part used. The result always has exactly
 FRAC_DIGITS fraction digits, a leading "0" when there are no integer digits, and no exponent.
*>
fn String Decimal.to_buffer(self, char[FORMAT_MAX_LEN]* buffer)
{
	uint128 mag = abs128(self.raw);
	sz pos = FORMAT_MAX_LEN;
	for (int digits = 0; mag != 0 || digits <= FRAC_DIGITS; digits++)
	{
		if (digits == FRAC_DIGITS && digits > 0) (*buffer)[--pos] = '.';
		(*buffer)[--pos] = (char)('0' + (int)(mag % 10));
		mag /= 10;
	}
	if (self.raw < 0) (*buffer)[--pos] = '-';
	return (String)(*buffer)[pos..];
}

fn sz? Decimal.to_format(&self, Formatter* formatter) @dynamic
{
	char[FORMAT_MAX_LEN] buffer;
	return formatter.print(self.to_buffer(&buffer));
}

fn String Decimal.to_string(self, Allocator allocator) => self.to_buffer(&&(char[FORMAT_MAX_LEN]){}).copy(allocator);
fn String Decimal.tto_string(self) => self.to_string(tmem);

<* Internal: builds a value of this type for mul_to, div_to and rescale. *>
fn Decimal? Decimal.finish_from(self, bool negative, Wide mag, bool inexact) => finish(negative, mag, inexact)!;

<*
 Range check a result. OVERFLOW takes precedence over INEXACT, which is returned if `inexact` is set.

 @return? math::OVERFLOW, INEXACT
*>
fn Decimal? finish(bool negative, Wide mag, bool inexact = false) <INT_DIGITS, FRAC_DIGITS> @private
{
	if (mag.hi != 0 || mag.lo >= LIMIT) return math::OVERFLOW~;
	if (inexact) return INEXACT~;
	Raw value = (Raw)mag.lo;
	return { negative ? -value : value };
}

fn Decimal finish_saturating(bool negative, Wide mag) <INT_DIGITS, FRAC_DIGITS> @private
{
	Raw value = mag.hi != 0 || mag.lo >= LIMIT ? (Raw)(LIMIT - 1) : (Raw)mag.lo;
	return { negative ? -value : value };
}

fn Decimal finish_wrapping(bool negative, Wide mag) <INT_DIGITS, FRAC_DIGITS> @private
{
	uint128 modulus = 2 * LIMIT - 1;
	Wide rem;
	divmod(mag, wide(modulus), &rem);
	uint128 value = rem.lo;
	if (value >= LIMIT)
	{
		value = modulus - value;
		negative = !negative;
	}
	return finish(negative, wide(value))!!;
}

// ---- Non-generic internals

const FORMAT_MAX_LEN = 41;

struct AllocationRemainder @private
{
	uint128 remainder;
	sz index;
}

fn int compare_remainders(AllocationRemainder* a, AllocationRemainder* b) @private
{
	if (a.remainder != b.remainder) return a.remainder > b.remainder ? -1 : 1;
	return a.index < b.index ? -1 : (int)(a.index > b.index);
}

<* Unsigned 256-bit integer *>
struct Wide @private
{
	uint128 hi;
	uint128 lo;
}

const uint128[39] POW10 @private = {
	1,
	10,
	100,
	1000,
	10000,
	100000,
	1000000,
	10000000,
	100000000,
	1000000000,
	10000000000,
	100000000000,
	1000000000000,
	10000000000000,
	100000000000000,
	1000000000000000,
	10000000000000000,
	100000000000000000,
	1000000000000000000,
	10000000000000000000,
	100000000000000000000,
	1000000000000000000000,
	10000000000000000000000,
	100000000000000000000000,
	1000000000000000000000000,
	10000000000000000000000000,
	100000000000000000000000000,
	1000000000000000000000000000,
	10000000000000000000000000000,
	100000000000000000000000000000,
	1000000000000000000000000000000,
	10000000000000000000000000000000,
	100000000000000000000000000000000,
	1000000000000000000000000000000000,
	10000000000000000000000000000000000,
	100000000000000000000000000000000000,
	1000000000000000000000000000000000000,
	10000000000000000000000000000000000000,
	100000000000000000000000000000000000000
};

macro uint128 abs128(int128 value) @private => value < 0 ? (uint128)0 - (uint128)value : (uint128)value;

macro Wide wide(uint128 value) @private => { 0, value };

<*
 Add two signed values as sign and magnitude, so that the sum of two 38-digit values can't overflow.
*>
fn uint128 add_signed(int128 a, int128 b, bool* negative) @private
{
	bool a_neg = a < 0;
	bool b_neg = b < 0;
	uint128 a_mag = abs128(a);
	uint128 b_mag = abs128(b);
	if (a_neg == b_neg)
	{
		*negative = a_neg;
		return a_mag + b_mag;
	}
	if (a_mag >= b_mag)
	{
		*negative = a_neg;
		return a_mag - b_mag;
	}
	*negative = b_neg;
	return b_mag - a_mag;
}

fn Wide mul128(uint128 a, uint128 b) @private
{
	if (a >> 64 == 0 && b >> 64 == 0) return { 0, a * b };
	uint128 a_lo = (ulong)a;
	uint128 a_hi = a >> 64;
	uint128 b_lo = (ulong)b;
	uint128 b_hi = b >> 64;
	uint128 ll = a_lo * b_lo;
	uint128 lh = a_lo * b_hi;
	uint128 hl = a_hi * b_lo;
	uint128 mid = (ll >> 64) + (ulong)lh + (ulong)hl;
	return { a_hi * b_hi + (lh >> 64) + (hl >> 64) + (mid >> 64), (mid << 64) | (ulong)ll };
}

<*
 @return? math::OVERFLOW : "If the product doesn't fit in 256 bits"
*>
fn Wide? mul_wide(Wide a, uint128 b) @private
{
	Wide lo = mul128(a.lo, b);
	Wide hi = mul128(a.hi, b);
	uint128 top = lo.hi + hi.lo;
	if (hi.hi != 0 || top < lo.hi) return math::OVERFLOW~;
	return { top, lo.lo };
}

<*
 @require exp >= 0 && exp <= 76
*>
fn Wide pow10_wide(int exp) @private
{
	if (exp <= 38) return wide(POW10[exp]);
	return mul128(POW10[38], POW10[exp - 38]);
}

fn bool ge256(Wide a, Wide b) @private => a.hi != b.hi ? a.hi > b.hi : a.lo >= b.lo;

fn Wide sub256(Wide a, Wide b) @private => { a.hi - b.hi - (uint128)(a.lo < b.lo), a.lo - b.lo };

<*
 Returns n / d and sets `*rem` to n % d.

 @require d.hi != 0 || d.lo != 0
*>
fn Wide divmod(Wide n, Wide d, Wide* rem) @private
{
	if (d.hi == 0)
	{
		uint128 dl = d.lo;
		if (n.hi == 0)
		{
			*rem = wide(n.lo % dl);
			return wide(n.lo / dl);
		}
		if (dl >> 64 == 0)
		{
			ulong[4] limbs = { (ulong)(n.hi >> 64), (ulong)n.hi, (ulong)(n.lo >> 64), (ulong)n.lo };
			ulong[4] q;
			uint128 r = 0;
			foreach (i, limb : limbs)
			{
				uint128 current = r << 64 | limb;
				q[i] = (ulong)(current / dl);
				r = current % dl;
			}
			*rem = wide(r);
			return { (uint128)q[0] << 64 | q[1], (uint128)q[2] << 64 | q[3] };
		}
		// Long division with 128-bit digits: the high digit directly, then the
		// low digit bit by bit, keeping the partial remainder below d.
		uint128 q_hi = n.hi / dl;
		uint128 r = n.hi % dl;
		uint128 q_lo = 0;
		for (int i = 127; i >= 0; i--)
		{
			bool carry = r >> 127 != 0;
			r = r << 1 | ((n.lo >> i) & 1);
			q_lo <<= 1;
			if (carry || r >= dl)
			{
				r -= dl;
				q_lo |= 1;
			}
		}
		*rem = wide(r);
		return { q_hi, q_lo };
	}
	// d >= 2^128, so the quotient fits in 128 bits.
	Wide r = { 0, 0 };
	uint128 q = 0;
	for (int i = 255; i >= 0; i--)
	{
		bool carry = r.hi >> 127 != 0;
		uint128 bit = i >= 128 ? (n.hi >> (i - 128)) & 1 : (n.lo >> i) & 1;
		r = { r.hi << 1 | r.lo >> 127, r.lo << 1 | bit };
		q <<= 1;
		if (carry || ge256(r, d))
		{
			r = sub256(r, d);
			q |= 1;
		}
	}
	*rem = r;
	return wide(q);
}

<*
 Decide whether a quotient with remainder `r` of divisor `d` rounds away from zero.
 EXACT truncates; callers report INEXACT for a non-zero remainder.
*>
fn bool round_up(DecimalRounding mode, bool negative, bool odd, Wide r, Wide d) @private
{
	if (r.hi == 0 && r.lo == 0) return false;
	switch (mode)
	{
		case TO_ZERO: return false;
		case AWAY_FROM_ZERO: return true;
		case CEILING: return !negative;
		case FLOOR: return negative;
		case EXACT: return false;
		default: break;
	}
	Wide rest = sub256(d, r);
	if (rest.hi != r.hi || rest.lo != r.lo) return !ge256(rest, r);
	switch (mode)
	{
		case HALF_EVEN: return odd;
		case HALF_AWAY_FROM_ZERO: return true;
		case HALF_TO_ZERO: return false;
		case HALF_CEILING: return !negative;
		case HALF_FLOOR: return negative;
		default: unreachable();
	}
}

<*
 Returns n / d rounded with the given mode, where `negative` is the sign of the result.
 Sets `*inexact` if the mode is EXACT and the remainder isn't zero.

 @require d.hi != 0 || d.lo != 0
*>
fn Wide round_div(bool negative, Wide n, Wide d, DecimalRounding mode, bool* inexact) @private
{
	Wide rem;
	Wide q = divmod(n, d, &rem);
	*inexact = mode == EXACT && (rem.hi != 0 || rem.lo != 0);
	if (round_up(mode, negative, (q.lo & 1) != 0, rem, d))
	{
		q.lo++;
		if (q.lo == 0) q.hi++;
	}
	return q;
}

<*
 Returns a * b * 10^shift, rounded with the given mode when shift is negative.

 @require shift >= -76 && shift <= 38
 @return? math::OVERFLOW
*>
fn Wide? mul_scaled(bool negative, uint128 a, uint128 b, int shift, DecimalRounding mode, bool* inexact) @private
{
	Wide product = mul128(a, b);
	*inexact = false;
	if (shift < 0) return round_div(negative, product, pow10_wide(-shift), mode, inexact);
	return mul_wide(product, POW10[shift]);
}

<*
 Returns a * 10^shift / b, rounded with the given mode.

 @require shift >= -38 && shift <= 76
 @return? math::OVERFLOW, DIVISION_BY_ZERO
*>
fn Wide? div_scaled(bool negative, uint128 a, uint128 b, int shift, DecimalRounding mode, bool* inexact) @private
{
	if (b == 0) return DIVISION_BY_ZERO~;
	*inexact = false;
	if (shift < 0) return round_div(negative, wide(a), mul128(b, POW10[-shift]), mode, inexact);
	Wide n = wide(a);
	if (shift > 38)
	{
		n = mul_wide(n, POW10[38])!;
		shift -= 38;
	}
	return round_div(negative, mul_wide(n, POW10[shift])!, wide(b), mode, inexact);
}
