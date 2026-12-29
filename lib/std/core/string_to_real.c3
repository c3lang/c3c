module std::core::string;
import std::math;

// Float parsing based on code in Musl floatscan.c by Rich Felker.
// Musl uses the MIT license, copied below:
// ----------------------------------------------------------------------
//   Copyright © 2005-2014 Rich Felker, et al.
//
//   Permission is hereby granted, free of charge, to any person obtaining
//   a copy of this software and associated documentation files (the
//   "Software"), to deal in the Software without restriction, including
//   without limitation the rights to use, copy, modify, merge, publish,
//   distribute, sublicense, and/or sell copies of the Software, and to
//   permit persons to whom the Software is furnished to do so, subject to
//   the following conditions:
//
//   The above copyright notice and this permission notice shall be
//   included in all copies or substantial portions of the Software.
//
//   THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND,
//   EXPRESS OR IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF
//   MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT.
//   IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY
//   CLAIM, DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT,
//   TORT OR OTHERWISE, ARISING FROM, OUT OF OR IN CONNECTION WITH THE
//   SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
//   ----------------------------------------------------------------------

const KMAX = 128;
const MASK = KMAX - 1;
const B1B_DIG = 2;
const uint[2] B1B_MAX = { 9007199, 254740991 };

<*
 @require chars.len > 0
*>
macro double? decfloat(char[] chars, int $bits, int $emin, int sign)
{
	uint[KMAX] x;
	const uint[2] TH = B1B_MAX;
	int emax = - $emin - $bits + 3;

	const uint[*] P10S = { 10, 100, 1000, 10000, 100000, 1000000, 10000000, 100000000 };
	sz index;
	bool got_digit = chars[0] == '0';
	bool got_rad;
	long lrp, dc;
	int k, j, lnz;
	sz len = chars.len;
	sz last_char = len - 1;

	assert(len);

	char c @noinit;
	// Skip past first characters
	while ((c = chars[index]) == '0')
	{
		if (index == last_char) return sign * 0.0;
		index++;
	}

	if (c == '.')
	{
		got_rad = true;
		if (index == last_char)
		{
			if (!got_digit) return MALFORMED_FLOAT~;
			return sign * 0.0;
		}
		if (index != last_char && (c = chars[++index]) == '0')
		{
			lrp--;
			got_digit = true;
			while (last_char != index && (c = chars[++index]) == '0')
			{
				lrp--;
			}
		}
	}

	while ((char)(c - '0') < 10u || c == '.')
	{
		switch
		{
			case c == '.':
				if (got_rad) return MALFORMED_FLOAT~;
				got_rad = true;
				lrp = dc;
			case k < KMAX - 3:
				dc++;
				if (c != '0') lnz = (int)dc;
				if (j)
				{
					x[k] = x[k] * 10 + c - '0';
				}
				else
				{
					x[k] = c - '0';
				}
				if (++j == 9)
				{
					k++;
					j = 0;
				}
				got_digit = true;
			default:
				dc++;
				if (c != '0') x[KMAX - 4] |= 1;

		}
		if (++index == len) break;
		c = chars[index];
	}
	if (!got_rad) lrp = dc;
	if (!got_digit) return MALFORMED_FLOAT~;
	if ((c | 32) == 'e')
	{
		if (last_char == index) return MALFORMED_FLOAT~;
		long e10 = String.to_long((String)chars[index + 1..]) ?? MALFORMED_FLOAT~!;
		lrp += e10;
	}
	else if (index != len)
	{
		return MALFORMED_FLOAT~;
	}
	// Handle zero specially to avoid nasty special cases later
	if (!x[0]) return sign * 0.0;

	// Optimize small integers (w/no exponent) and over/under-flow
	if (lrp == dc && dc < 10 && ($bits > 30 || (ulong)x[0] >> $bits == 0)) return sign * (double)x[0];
	if (lrp > - $emin / 2) return FLOAT_OUT_OF_RANGE~;
	if (lrp < $emin - 2 * math::DOUBLE_MANT_DIG) return FLOAT_OUT_OF_RANGE~;

	// Align incomplete final B1B digit
	if (j)
	{
		for (; j < 9; j++) x[k] *= 10;
		k++;
		j = 0;
	}

	int a;
	int z = k;
	int e2;
	long rp = lrp;

	// Optimize small to mid-size integers (even in exp. notation)
	if (lnz < 9 && lnz <= rp && rp < 18)
	{
		if (rp == 9) return sign * (double)x[0];
		if (rp < 9) return sign * (double)x[0] / P10S[8 - rp];
		int bitlim = $bits - 3 * (int)(rp - 9);
		if (bitlim > 30 || x[0] >> bitlim == 0) return sign * (double)x[0] * P10S[rp - 10];
	}

	// Drop trailing zeros
	while (!x[z - 1]) z--;

	// Align radix point to B1B digit boundary
	if (rp % 9)
	{
		long rpm9 = rp >= 0 ? rp % 9 : rp % 9 + 9;
		uint p10 = P10S[8 - rpm9];
		uint carry = 0;
		for (k = a; k != z; k++)
		{
			uint tmp = x[k] % p10;
			x[k] = x[k] / p10 + carry;
			carry = 1000000000 / p10 * tmp;
			if (k == a && !x[k])
			{
				a = (a + 1) & MASK;
				rp -= 9;
			}
		}
		if (carry) x[z++] = carry;
		rp += 9 - rpm9;
	}

	// Upscale until desired number of bits are left of radix point
	while (rp < 9 * B1B_DIG || (rp == 9 * B1B_DIG && x[a] < TH[0]))
	{
		uint carry = 0;
		e2 -= 29;
		for (k = (z - 1) & MASK; ; k = (k - 1) & MASK)
		{
			ulong tmp = (ulong)x[k] << 29 + carry;
			if (tmp > 1000000000)
			{
				carry = (uint)(tmp / 1000000000);
				x[k] = (uint)(tmp % 1000000000);
			}
			else
			{
				carry = 0;
				x[k] = (uint)tmp;
			}
			if (k == (z - 1) & MASK && k != a && !x[k]) z = k;
			if (k == a) break;
		}
		if (carry)
		{
			rp += 9;
			a = (a - 1) & MASK;
			if (a == z)
			{
				z = (z - 1) & MASK;
				x[(z - 1) & MASK] |= x[z];
			}
			x[a] = carry;
		}
	}

	// Downscale until exactly number of bits are left of radix point
	while (true)
	{
		uint carry = 0;
		int sh = 1;
		int i;
		for (i = 0; i < B1B_DIG; i++)
		{
			k = (a + i) & MASK;
			if (k == z || x[k] < TH[i])
			{
				i = B1B_DIG;
				break;
			}
			if (x[(a + i) & MASK] > TH[i]) break;
		}
		if (i == B1B_DIG && rp == 9 * B1B_DIG) break;
		if (rp > 9 + 9 * B1B_DIG) sh = 9;
		e2 += sh;
		for (k = a; k != z; k = (k + 1) & MASK)
		{
			uint tmp = x[k] & (1 << sh - 1);
			x[k] = x[k] >> sh + carry;
			carry = (1000000000 >> sh) * tmp;
			if (k == a && !x[k])
			{
				a = (a + 1) & MASK;
				i--;
				rp -= 9;
			}
		}
		if (carry)
		{
			if ((z + 1) & MASK != a)
			{
				x[z] = carry;
				z = (z + 1) & MASK;
			}
			else
			{
				x[(z - 1) & MASK] |= 1;
			}
		}
	}

	// Assemble desired bits into floating point variable
	double y;
	int i;
	for (i = 0; i < B1B_DIG; i++)
	{
		if ((a + i) & MASK == z) x[(z = (z + 1) & MASK) - 1] = 0;
		y = 1000000000.0 * y + x[(a + i) & MASK];
	}

	y *= sign;

	bool denormal;
	// Limit precision for denormal results
	int bits = $bits;
	if (bits > math::DOUBLE_MANT_DIG + e2 - $emin)
	{
		bits = math::DOUBLE_MANT_DIG + e2 - $emin;
		if (bits < 0) bits = 0;
		denormal = true;
	}

	// Calculate bias term to force rounding, move out lower bits
	double bias;
	double frac;
	if (bits < math::DOUBLE_MANT_DIG)
	{
		bias = math::copysign(math::scalbn(1, 2 * math::DOUBLE_MANT_DIG - bits - 1), y);
		frac = y % math::scalbn(1, math::DOUBLE_MANT_DIG - bits);
		y -= frac;
		y += bias;
	}

	// Process tail of decimal input so it can affect rounding
	if ((a + i) & MASK != z)
	{
		uint t = x[(a + i) & MASK];
		switch
		{
			case t < 500000000 && (t || (a + i + 1) & MASK != z):
				frac += 0.25 * sign;
			case t > 500000000:
				frac += 0.75 * sign;
			case t == 500000000:
				if ((a + i + 1) & MASK == z)
				{
					frac += 0.5 * sign;
				}
				else
				{
					frac += 0.75 * sign;
				}
		}
		if (math::DOUBLE_MANT_DIG - bits >= 2 && !(frac % 1)) frac += sign;
	}

	y += frac;
	y -= bias;

	if ((e2 + math::DOUBLE_MANT_DIG) & int::max > emax - 5)
	{
		if (math::abs(y) >= 0x1p53)
		{
			if (denormal && bits == math::DOUBLE_MANT_DIG + e2 - $emin)
			{
				denormal = false;
				y *= 0.5;
				e2++;
			}
		}
		if (e2 + math::DOUBLE_MANT_DIG > emax) return FLOAT_OUT_OF_RANGE~;
	}
	return math::scalbn(y, e2);
}

macro double? hexfloat(char[] chars, int $bits, int $emin, int sign)
{
	double scale = 1;
	uint x;
	long rp;
	long dc;
	char c @noinit;
	bool got_rad;
	bool got_digit = chars[0] == '0';
	bool got_tail;
	sz len = chars.len;
	sz last_char = len - 1;
	sz index;
	double y;

	// Skip past first characters
	while ((c = chars[index]) == '0')
	{
		if (index == last_char) return sign * 0.0;
		index++;
	}
	if (c == '.')
	{
		got_rad = true;
		if (index == last_char)
		{
			if (!got_digit) return MALFORMED_FLOAT~;
			return sign * 0.0;
		}
		if (index != last_char && (c = chars[++index]) == '0')
		{
			rp--;
			got_digit = true;
			while (last_char != index && (c = chars[++index]) == '0')
			{
				rp--;
			}
		}
	}

	while ((c - '0') < 10u || ((c | 32) - 'a') < 6u || c == '.')
	{
		if (c == '.')
		{
			if (got_rad) return MALFORMED_FLOAT~;
			got_rad = true;
			rp = dc;
		}
		else
		{
			got_digit = true;
			uint d = c > '9' ? ((c | 32) + 10 - 'a') : (c - '0');
			switch
			{
				case dc < 8:
					x = x * 16 + d;
				case dc < math::DOUBLE_MANT_DIG / 4 + 1:
					y += d * (scale /= 16);
					got_tail = true;
				case d && !got_tail:
					y += 0.5 * scale;
					got_tail = true;
			}
			dc++;
		}
		if (++index == len) break;
		c = chars[index];
	}
	if (!got_digit) return MALFORMED_FLOAT~;
	if (!got_rad) rp = dc;
	for (; dc < 8; dc++) x *= 16;

	long e2;
	if ((c | 32) == 'p')
	{
		long e2val = String.to_long((String)chars[index + 1..]) ?? MALFORMED_FLOAT~!;
		e2 = e2val;
	}
	else if (index != len)
	{
		return MALFORMED_FLOAT~;
	}
	e2 += 4 * rp - 32;
	if (!x) return sign * 0.0;
	if (e2 > -$emin) return FLOAT_OUT_OF_RANGE~;
	if (e2 < $emin - 2 * math::DOUBLE_MANT_DIG) return FLOAT_OUT_OF_RANGE~;

	while (x < 0x80000000)
	{
		if (y >= 0.5)
		{
			x += x + 1;
			y += y - 1;
		}
		else
		{
			x += x;
			y += y;
		}
		e2--;
	}
	int bits = $bits;
	if ($bits > 32 + e2 - $emin)
	{
		bits = (int)(32 + e2 - $emin);
		if (bits < 0) bits = 0;
	}
	double bias;
	if (bits < math::DOUBLE_MANT_DIG)
	{
		bias = math::copysign(math::scalbn(1, 32 + math::DOUBLE_MANT_DIG - bits - 1), (double)sign);
	}

	if (bits < 32 && y && !(x & 1))
	{
		x++;
		y = 0;
	}
	y = bias + sign * (double)x + sign * y;
	y -= bias;
	if (!y) return FLOAT_OUT_OF_RANGE~;

	return math::scalbn(y, (int)e2);
}

// 10^(28 * i - 364), the upper 128 bits, rounded down.
const ulong[2][*] POWERS_OF_1E28 @private = {
	{ 0xe1afa13afbd14d6d, 0x82189c09a3a1ec21 }, // 1e-364
	{ 0xe3e27a444d8d98b7, 0xfd1b1b2308169b25 }, // 1e-336
	{ 0xe61acf033d1a45df, 0x6fb92487298e33bd }, // 1e-308
	{ 0xe858ad248f5c22c9, 0xd1b3400f8f9cff68 }, // 1e-280
	{ 0xea9c227723ee8bcb, 0x465e15a979c1cadc }, // 1e-252
	{ 0xece53cec4a314ebd, 0xa4f8bf5635246428 }, // 1e-224
	{ 0xef340a98172aace4, 0x86fb897116c87c34 }, // 1e-196
	{ 0xf18899b1bc3f8ca1, 0xdc44e6c3cb279ac1 }, // 1e-168
	{ 0xf3e2f893dec3f126, 0x5a89dba3c3efccfa }, // 1e-140
	{ 0xf64335bcf065d37d, 0x4d4617b5ff4a16d5 }, // 1e-112
	{ 0xf8a95fcf88747d94, 0x75a44c6397ce912a }, // 1e-84
	{ 0xfb158592be068d2e, 0xeed6e2f0f0d56712 }, // 1e-56
	{ 0xfd87b5f28300ca0d, 0x8bca9d6e188853fc }, // 1e-28
	{ 0x8000000000000000, 0x0000000000000000 }, // 1e0
	{ 0x813f3978f8940984, 0x4000000000000000 }, // 1e28
	{ 0x82818f1281ed449f, 0xbff8f10e7a8921a4 }, // 1e56
	{ 0x83c7088e1aab65db, 0x792667c6da79e0fa }, // 1e84
	{ 0x850fadc09923329e, 0x03e2cf6bc604ddb0 }, // 1e112
	{ 0x865b86925b9bc5c2, 0x0b8a2392ba45a9b2 }, // 1e140
	{ 0x87aa9aff79042286, 0x90fb44d2f05d0842 }, // 1e168
	{ 0x88fcf317f22241e2, 0x441fece3bdf81f03 }, // 1e196
	{ 0x8a5296ffe33cc92f, 0x82bd6b70d99aaa6f }, // 1e224
	{ 0x8bab8eefb6409c1a, 0x1ad089b6c2f7548e }, // 1e252
	{ 0x8d07e33455637eb2, 0xdb0b487b6423e1e8 }, // 1e280
	{ 0x8e679c2f5e44ff8f, 0x570f09eaa7ea7648 }, // 1e308
};

// 10^i, shifted so that the top bit is set. These are exact.
const ulong[28] POWERS_OF_10 @private = {
	0x8000000000000000, 0xa000000000000000, 0xc800000000000000, 0xfa00000000000000,
	0x9c40000000000000, 0xc350000000000000, 0xf424000000000000, 0x9896800000000000,
	0xbebc200000000000, 0xee6b280000000000, 0x9502f90000000000, 0xba43b74000000000,
	0xe8d4a51000000000, 0x9184e72a00000000, 0xb5e620f480000000, 0xe35fa931a0000000,
	0x8e1bc9bf04000000, 0xb1a2bc2ec5000000, 0xde0b6b3a76400000, 0x8ac7230489e80000,
	0xad78ebc5ac620000, 0xd8d726b7177a8000, 0x878678326eac9000, 0xa968163f0a57b400,
	0xd3c21bcecceda100, 0x84595161401484a0, 0xa56fa5b99019a5c8, 0xcecb8f27f4200f3a,
};

const double[23] EXACT_POWERS_OF_10 @private = {
	1e0, 1e1, 1e2, 1e3, 1e4, 1e5, 1e6, 1e7, 1e8, 1e9, 1e10, 1e11,
	1e12, 1e13, 1e14, 1e15, 1e16, 1e17, 1e18, 1e19, 1e20, 1e21, 1e22
};

struct Decimal @private
{
	ulong digits;
	int exponent;
	bool truncated;
}

macro ulong load_eight(char* ptr) @private
{
	ulong value = mem::load((ulong*)ptr, 1);
	return env::BIG_ENDIAN ??? bswap(value) : value;
}

macro bool is_eight_digits(ulong v) @private
	=> !(((v + 0x4646464646464646) | (v - 0x3030303030303030)) & 0x8080808080808080);

macro ulong eight_digits(ulong v) @private
{
	v -= 0x3030303030303030;
	v = v * 10 + (v >> 8);
	return (((v & 0xff000000ff) * 0x000f424000000064) + (((v >> 16) & 0xff000000ff) * 0x0000271000000001)) >> 32;
}

<*
 Split a plain decimal number into digits and exponent. If there are more than 19 digits, then the rest
 are dropped and `truncated` is set.

 @param [&inout] self
 @param [in] chars

 @return "false if the general conversion is needed, or the number is malformed"
*>
fn bool decimal_parse(Decimal* self, char[] chars)
{
	char* ptr = chars.ptr;
	char* end = ptr + chars.len;
	char* start = ptr;
	ulong digits;
	while (ptr < end && (*ptr).is_digit()) digits = digits * 10 + (ulong)(*ptr++ - '0');
	sz count = ptr - start;
	long exponent;
	char* digits_end = ptr;
	if (ptr < end && *ptr == '.')
	{
		char* fraction = ++ptr;
		while (end - ptr >= 8)
		{
			ulong value = load_eight(ptr);
			if (!is_eight_digits(value)) break;
			digits = digits * 100000000 + eight_digits(value);
			ptr += 8;
		}
		while (ptr < end && (*ptr).is_digit()) digits = digits * 10 + (ulong)(*ptr++ - '0');
		exponent = (long)(fraction - ptr);
		count -= (sz)exponent;
		digits_end = ptr;
	}
	if (!count) return false;
	if (ptr < end)
	{
		if ((*ptr++ | 32) != 'e' || ptr == end) return false;
		bool negative = *ptr == '-';
		if (negative || *ptr == '+') ptr++;
		if (ptr == end || end - ptr > 5) return false;
		int value;
		for (; ptr < end; ptr++)
		{
			if (!(*ptr).is_digit()) return false;
			value = value * 10 + *ptr - '0';
		}
		exponent += (long)(negative ? -value : value);
	}
	self.truncated = false;
	if (count > 19)
	{
		digits = 0;
		for (ptr = start; ptr < digits_end; ptr++)
		{
			if (*ptr == '.') continue;
			count--;
			digits = digits * 10 + (ulong)(*ptr - '0');
			if (digits >= 1000000000000000000) break;
		}
		if (count > 0)
		{
			self.truncated = true;
			exponent += count;
		}
	}
	if (exponent < -364 || exponent > 335) return false;
	self.digits = digits;
	self.exponent = (int)exponent;
	return true;
}

<*
 Multiply the digits with a 128 bit approximation of the power of ten. This gives the correctly rounded
 result, unless the exact value is too close to the middle between two floats to tell.

 @return? NOT_FOUND : "If the general conversion is needed, or the number is malformed"
*>
macro fast_decimal(String chars, $Type) @private
{
	$if $Type == double:
		const int MANTISSA_BITS = math::DOUBLE_MANT_DIG;
		const int MIN_EXPONENT = math::DOUBLE_MIN_EXP - 1;
		const int EXACT_POWERS = 22;
	$else
		const int MANTISSA_BITS = math::FLOAT_MANT_DIG;
		const int MIN_EXPONENT = math::FLOAT_MIN_EXP - 1;
		const int EXACT_POWERS = 10;
	$endif
	bool negative = chars.len > 0 && chars[0] == '-';
	Decimal d @noinit;
	if (!decimal_parse(&d, negative ? chars[1..] : chars)) return NOT_FOUND~;
	if (!d.digits || !d.exponent && !d.truncated)
	{
		$Type value = ($Type)d.digits;
		return negative ? -value : value;
	}

	$if !env::X86:
		if (d.digits < 1ul << MANTISSA_BITS && math::abs(d.exponent) <= EXACT_POWERS)
		{
			$Type value = ($Type)d.digits;
			$Type power = ($Type)EXACT_POWERS_OF_10[math::abs(d.exponent)];
			value = d.exponent < 0 ? value / power : value * power;
			return negative ? -value : value;
		}
	$endif

	uint index = (uint)(d.exponent + 364);
	ulong[2] big = POWERS_OF_1E28[index / 28];
	ulong small = POWERS_OF_10[index % 28];
	uint128 power = (uint128)big[0] * small + (((uint128)big[1] * small) >> 64);
	if (!(power >> 127)) power <<= 1;

	int shift = (int)d.digits.clz();
	ulong digits = d.digits << shift;
	uint128 product = (uint128)(ulong)(power >> 64) * digits + (((uint128)(ulong)power * digits) >> 64);
	// The exact product is at most this much larger.
	uint128 max_error = d.truncated ? (uint128)1 << (64 + shift) + 8 : 8;

	ulong high = (ulong)(product >> 64);
	int top_bit = 63 - (int)high.clz();
	int exponent = (217706 * d.exponent) >> 16 + 1 - shift + top_bit;
	int dropped = top_bit - (MANTISSA_BITS - 1);
	if (exponent < MIN_EXPONENT)
	{
		dropped += MIN_EXPONENT - exponent;
		exponent = MIN_EXPONENT;
		if (dropped > 63) return NOT_FOUND~;
	}
	if (exponent > 1 - MIN_EXPONENT) return NOT_FOUND~;
	uint128 half = (uint128)1 << (dropped + 63);
	uint128 rest = product & (half * 2 - 1);
	if (half - rest <= max_error) return NOT_FOUND~;

	ulong mantissa = high >> dropped + (ulong)(rest > half);
	ulong bits = mantissa + (ulong)(exponent - MIN_EXPONENT) << (MANTISSA_BITS - 1);
	$if $Type == double:
		double value = bitcast(bits, double);
	$else
		float value = bitcast((uint)bits, float);
	$endif
	if (value == $Type::inf) return NOT_FOUND~;
	return negative ? -value : value;
}

macro _string_to_real(String chars, $Type) @private
{
	int sign = 1;
	$switch $Type:
	$case float:
		const int BITS = math::FLOAT_MANT_DIG;
		const int EMIN = math::FLOAT_MIN_EXP - BITS;
	$case double:
		const int BITS = math::DOUBLE_MANT_DIG;
		const int EMIN = math::DOUBLE_MIN_EXP - BITS;
	$default:
		$error "Unexpected type";
	$endswitch

	if (chars.len && (chars[0] <= ' ' || chars[^1] <= ' ')) chars = chars.trim();
	if (!chars.len) return MALFORMED_FLOAT~;

	if (try value = fast_decimal(chars, $Type)) return value;

	if (chars.len != 1)
	{
		switch (chars[0])
		{
			case '-':
				sign = -1;
				nextcase;
			case '+':
				chars = chars[1..];
		}
	}
	chars = chars.trim();
	if (!chars.len) return MALFORMED_FLOAT~;

	if (chars == "infinity" || chars == "INFINITY") return sign * $Type::inf;
	if (chars == "NAN" || chars == "nan") return $Type::nan;

	if (chars.len > 2 && chars[0] == '0' && (chars[1] | 32) == 'x')
	{
		return ($Type)hexfloat((char[])chars[2..], BITS, EMIN, sign);
	}
	return ($Type)decfloat((char[])chars, BITS, EMIN, sign);
}

