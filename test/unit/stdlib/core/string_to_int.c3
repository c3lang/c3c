module string_to_int;
import std::io, std::math;

const N = 2560;
macro String[] m() @const
{
	String[N] $strings = {};
	$foreach $i : math::iota(int[N]):
		$strings[$i] = @sprintf("%s", $i);
	$endforeach
	return $strings[..];
}

macro String[] m2() @const
{
	String[N] $strings = {};
	$foreach $i : math::iota(int[N]):
		$strings[$i] = @sprintf("%s", -$i);
	$endforeach
	return $strings;
}

fn void string_to_char() @test
{
	int valid = 0;
	foreach (str : m())
	{
		char? x = string::to_integer{char}(str);
		if (try x) valid++;
	}
	assert(valid == 256);
}
fn void string_to_ichar() @test
{
	int valid = 0;
	foreach (str : m2())
	{
		ichar? x = string::to_integer{ichar}(str);
		if (try x) valid++;
	}
	assert(valid == 129);
}

fn void to_integer_accepts_trailing_blanks() @test
{
	assert("123 ".to_long()!! == 123);
	assert("123\t".to_long()!! == 123);
	assert("  -123 \t".to_long()!! == -123);
}

fn void to_integer_rejects_non_digit_chars_in_hex_base() @test
{
	String[*] non_digits = { ":", ";", "<", "=", ">", "?", "@" };
	foreach (s : non_digits)
	{
		assert(@catch(string::to_integer{int}(s, 16)), "base 16: '%s' must be rejected as non-digit", s);
		assert(@catch(string::to_integer{int}(s, 11)), "base 11: '%s' must be rejected as non-digit", s);
		assert(@catch(string::to_integer{int}(s, 10)), "base 10: '%s' must be rejected as non-digit", s);
	}

	assert(@catch(string::to_integer{int}(":F", 16)));
	assert(@catch(string::to_integer{int}("::", 16)));
	assert(@catch(string::to_integer{int}("A:F", 16)));
	assert(@catch(string::to_integer{int}("<5", 16)));

	assert(string::to_integer{int}("AB", 16)!! == 0xAB);
	assert(string::to_integer{int}("ff", 16)!! == 0xFF);
	assert(string::to_integer{int}("0xAF")!! == 0xAF);
	assert(string::to_integer{int}("10", 16)!! == 0x10);
	assert(string::to_integer{int}("9", 16)!! == 9);
	assert(string::to_integer{int}("A", 16)!! == 10);
}

macro check_integer(String text, $Type, expected)
{
	// An exact copy on the heap, so that sanitizers can find overreads.
	char[] exact = mem::new_array(char, text.len);
	defer mem::free(exact);
	exact[..] = text[..];
	test::eq(string::to_integer{$Type}((String)exact)!!, expected);
}

fn void to_integer_every_length() @test
{
	const String DIGITS = "12345678901234567890123456789012345678";
	uint128 expected;
	foreach (i, c : DIGITS)
	{
		sz len = i + 1;
		expected = expected * 10 + (uint128)(c - '0');
		check_integer(DIGITS[:len], uint128, expected);
		check_integer(DIGITS[:len], int128, (int128)expected);
		if (len <= 20) check_integer(DIGITS[:len], ulong, (ulong)expected);
		if (len <= 19) check_integer(DIGITS[:len], long, (long)expected);
		if (len <= 10) check_integer(DIGITS[:len], int, (int)expected);
		@pool()
		{
			check_integer(string::tformat("-%s", DIGITS[:len]), int128, -(int128)expected);
			check_integer(string::tformat("000000000000000000000000%s", DIGITS[:len]), uint128, expected);
			if (len <= 19) check_integer(string::tformat(" \t+%s \t", DIGITS[:len]), long, (long)expected);
			if (len <= 19) check_integer(string::tformat("-%s", DIGITS[:len]), long, -(long)expected);
		};
	}
}

fn void to_integer_rejects_any_bad_char() @test
{
	char[38] buffer;
	for (sz len = 1; len <= buffer.len; len++)
	{
		for (sz i = 0; i < len; i++)
		{
			foreach (c : (char[]){ '/', ':', '-', '.', 0, 'x', 0x80, 0xb0, 0xff })
			{
				// These are a sign or a prefix.
				if (i == 0 && c == '-' || i == 1 && c == 'x') continue;
				buffer[:len] = '0';
				buffer[i] = c;
				test::@error(((String)buffer[:len]).to_int(), string::MALFORMED_INTEGER);
				test::@error(((String)buffer[:len]).to_uint128(), string::MALFORMED_INTEGER);
			}
		}
	}
}

fn void to_integer_limits() @test
{
	test::eq("127".to_ichar()!!, ichar::max);
	test::eq("-128".to_ichar()!!, ichar::min);
	test::eq("255".to_char()!!, char::max);
	test::eq("32767".to_short()!!, short::max);
	test::eq("-32768".to_short()!!, short::min);
	test::eq("65535".to_ushort()!!, ushort::max);
	test::eq("2147483647".to_int()!!, int::max);
	test::eq("-2147483648".to_int()!!, int::min);
	test::eq("4294967295".to_uint()!!, uint::max);
	test::eq("9223372036854775807".to_long()!!, long::max);
	test::eq("-9223372036854775808".to_long()!!, long::min);
	test::eq("18446744073709551615".to_ulong()!!, ulong::max);
	test::eq("00018446744073709551615".to_ulong()!!, ulong::max);
	test::eq("01844674407370955161".to_ulong()!!, 1844674407370955161ul);
	test::eq("170141183460469231731687303715884105727".to_int128()!!, int128::max);
	test::eq("-170141183460469231731687303715884105728".to_int128()!!, int128::min);
	test::eq("99999999999999999999".to_int128()!!, (int128)9999999999 * 10000000000 + 9999999999);
	test::eq("340282366920938463463374607431768211455".to_uint128()!!, uint128::max);

	test::@error("128".to_ichar(), string::INTEGER_OVERFLOW);
	test::@error("-129".to_ichar(), string::INTEGER_OVERFLOW);
	test::@error("256".to_char(), string::INTEGER_OVERFLOW);
	test::@error("32768".to_short(), string::INTEGER_OVERFLOW);
	test::@error("-32769".to_short(), string::INTEGER_OVERFLOW);
	test::@error("65536".to_ushort(), string::INTEGER_OVERFLOW);
	test::@error("2147483648".to_int(), string::INTEGER_OVERFLOW);
	test::@error("-2147483649".to_int(), string::INTEGER_OVERFLOW);
	test::@error("4294967296".to_uint(), string::INTEGER_OVERFLOW);
	test::@error("9223372036854775808".to_long(), string::INTEGER_OVERFLOW);
	test::@error("-9223372036854775809".to_long(), string::INTEGER_OVERFLOW);
	test::@error("18446744073709551616".to_ulong(), string::INTEGER_OVERFLOW);
	test::@error("19999999999999999999".to_ulong(), string::INTEGER_OVERFLOW);
	test::@error("28446744073709551616".to_ulong(), string::INTEGER_OVERFLOW);
	test::@error("36893488147419103233".to_ulong(), string::INTEGER_OVERFLOW);
	test::@error("36893488147419103233".to_int(), string::INTEGER_OVERFLOW);
	test::@error("170141183460469231731687303715884105728".to_int128(), string::INTEGER_OVERFLOW);
	test::@error("-170141183460469231731687303715884105729".to_int128(), string::INTEGER_OVERFLOW);
	test::@error("340282366920938463463374607431768211456".to_uint128(), string::INTEGER_OVERFLOW);
}

fn void to_integer_signs_and_blanks() @test
{
	test::eq("-0".to_int()!!, 0);
	test::eq("+7".to_uint()!!, 7u);
	test::@error("-0".to_uint(), string::NEGATIVE_VALUE);
	test::@error("-1".to_uint128(), string::NEGATIVE_VALUE);
	test::@error("".to_int(), string::EMPTY_STRING);
	test::@error(" \t".to_int(), string::EMPTY_STRING);
	foreach (s : (String[]){ "-", "+", " -", "- 1", "+-1", "--1", "1 2", "1\n", "12345678 9", "123456789 1", "0x", "1x1" })
	{
		test::@error(s.to_int(), string::MALFORMED_INTEGER);
	}
	test::eq("0x12345678".to_int()!!, 0x12345678);
	test::eq("0b101".to_int()!!, 5);
	test::eq("0o17".to_int()!!, 15);
	test::eq("12345670".to_int(8)!!, 0o12345670);
	test::eq("12345678".to_int(9)!!, 6053444);
}

// A trailing blank is always handled digit by digit.
fn void to_integer_limits_with_trailing_blank() @test
{
	test::eq("-128 ".to_ichar()!!, ichar::min);
	test::eq("9223372036854775807 ".to_long()!!, long::max);
	test::eq("-9223372036854775808 ".to_long()!!, long::min);
	test::eq("18446744073709551615 ".to_ulong()!!, ulong::max);
	test::eq("-170141183460469231731687303715884105728 ".to_int128()!!, int128::min);
	test::@error("-129 ".to_ichar(), string::INTEGER_OVERFLOW);
	test::@error("18446744073709551616 ".to_ulong(), string::INTEGER_OVERFLOW);
}
