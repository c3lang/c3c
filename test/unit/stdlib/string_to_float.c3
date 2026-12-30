module string_to_float_tests;

fn void test_float() @test
{
	assert(String.to_float("1.2")!! == 1.2f);
	assert(String.to_float("10")!! == 10f);
	assert(String.to_float(".7647834")!! == 0.7647834f);
	assert(String.to_float("0.213232")!! == 0.213232f);
	assert(String.to_float("000001.487348")!! == 000001.487348f);
	assert(String.to_float("3.54500000")!! == 3.54500000f);
	assert(String.to_float("4.0")!! == 4.0f);
	assert(String.to_float("-23.545")!! == -23.545f);
	assert(String.to_float("1.5555555555555")!! == 1.5555555555555f);
	assert(String.to_float("1.5555555555556666")!! == 1.5555555555556666f);
	test::@error("+".to_float(), string::MALFORMED_FLOAT);
	test::@error("-".to_float(), string::MALFORMED_FLOAT);
}

fn void test_double() @test
{
	assert(String.to_double("1.2")!! == 1.2);
	assert(String.to_double("10")!! == 10);
	assert(String.to_double(".7647834")!! == 0.7647834);
	assert(String.to_double("0.213232")!! == 0.213232);
	assert(String.to_double("000001.487348")!! == 000001.487348);
	assert(String.to_double("3.54500000")!! == 3.54500000);
	assert(String.to_double("4.0")!! == 4.0);
	assert(String.to_double("-23.545")!! == -23.545);
	assert(String.to_double("1.5555555555555")!! == 1.5555555555555);
	assert(String.to_double("1.5555555555556666")!! == 1.5555555555556666);
	test::@error("+".to_double(), string::MALFORMED_FLOAT);
	test::@error("-".to_double(), string::MALFORMED_FLOAT);
}

fn void test_hex_float_rejects_trailing_garbage() @test
{
	test::@error("0x1g".to_float(), string::MALFORMED_FLOAT);
	test::@error("0x1.8z2".to_float(), string::MALFORMED_FLOAT);
	test::@error("0x1g".to_double(), string::MALFORMED_FLOAT);
	test::@error("0x1.8z2".to_double(), string::MALFORMED_FLOAT);
}

fn void test_hex_float_zero() @test
{
	assert("0x0p+0".to_double()!! == 0.0);
	assert("0x0.0p+0".to_double()!! == 0.0);
	assert("0x00.00p+0".to_double()!! == 0.0);
	assert("0x0.".to_double()!! == 0.0);
	assert("0x0.0".to_double()!! == 0.0);
	assert("0x0p+0".to_float()!! == 0.0f);
	assert(1.0 / "0x0".to_double()!! == double::inf);
	assert(1.0 / "-0x0".to_double()!! == -double::inf);
	assert(1.0 / "-0x0.0".to_double()!! == -double::inf);
	assert(1.0 / "-0x0p+0".to_double()!! == -double::inf);
	assert(1.0f / "-0x0".to_float()!! == -float::inf);
	test::@error("0x.".to_double(), string::MALFORMED_FLOAT);
	test::@error("0x.p0".to_double(), string::MALFORMED_FLOAT);
}

fn void test_hex_float_without_exponent() @test
{
	assert("0x1".to_double()!! == 1.0);
	assert("0x10".to_double()!! == 16.0);
	assert("0x1.8".to_double()!! == 1.5);
	assert("0x.8".to_double()!! == 0.5);
	assert("0xA.8".to_float()!! == 10.5f);
	assert("0x1.8p1".to_double()!! == 3.0);
	assert("-0x1.8p-1".to_double()!! == -0.75);
	test::@error("0x1q".to_double(), string::MALFORMED_FLOAT);
	test::@error("0x1p".to_double(), string::MALFORMED_FLOAT);
	test::@error("0x1.8.1".to_double(), string::MALFORMED_FLOAT);
}

fn void test_decimal_float_rejects_trailing_garbage() @test
{
	test::@error("1x".to_double(), string::MALFORMED_FLOAT);
	test::@error("1.5q".to_double(), string::MALFORMED_FLOAT);
	test::@error("0q".to_double(), string::MALFORMED_FLOAT);
	test::@error("1e".to_double(), string::MALFORMED_FLOAT);
	test::@error("1x".to_float(), string::MALFORMED_FLOAT);
	test::@error("0.0p+0".to_double(), string::MALFORMED_FLOAT);
	assert("1e2".to_double()!! == 100.0);
	assert("1.5".to_double()!! == 1.5);
	assert(1.0 / "-0".to_double()!! == -double::inf);
	assert(1.0 / "-0.0e5".to_double()!! == -double::inf);
}

struct ExpectedBits @private
{
	String text;
	ulong bits;
}

// Exact ties, neighbours of ties, the ends of the ranges, subnormals, and more digits than fit in 64 bits.
fn void test_double_correctly_rounded() @test
{
	const ExpectedBits[*] EXPECTED = {
		{ "0.1", 0x3fb999999999999a },
		{ "-123.456", 0xc05edd2f1a9fbe77 },
		{ "1e22", 0x4480f0cf064dd592 },
		{ "1e23", 0x44b52d02c7e14af6 },
		{ "1e-22", 0x3b5e392010175ee6 },
		{ "1e-23", 0x3b282db34012b251 },
		{ "8.41e21", 0x447c7e83209e90b2 },
		{ "9007199254740991", 0x433fffffffffffff },
		{ "9007199254740993", 0x4340000000000000 },
		{ "9007199254740995", 0x4340000000000002 },
		{ "9007199254740993.0", 0x4340000000000000 },
		{ "9007199254740992.9", 0x4340000000000000 },
		{ "9007199254740993.00000000000000000001", 0x4340000000000001 },
		{ "18446744073709551615", 0x43f0000000000000 },
		{ "18446744073709551616", 0x43f0000000000000 },
		{ "9999999999999999999e10", 0x45f431e0fae6d721 },
		{ "0.000000000000000000000000000012345678901234567890123456789", 0x39ef4ccdc0b84173 },
		{ "12345678901234567890123456789", 0x45c3f20d99235f65 },
		{ "12345678901234567890.123456789e-15", 0x40c81cd6e63c53d7 },
		{ "00000000000000000000000000001.5", 0x3ff8000000000000 },
		{ "1.7976931348623157e308", 0x7fefffffffffffff },
		{ "-1.7976931348623157e308", 0xffefffffffffffff },
		{ "-1.2345678901234567e300", 0xfe3d7ee8bcbbd351 },
		{ "1152921504606847104", 0x43b0000000000000 },
		{ "1152921504606847104.5", 0x43b0000000000001 },
		{ "1e308", 0x7fe1ccf385ebc8a0 },
		{ "2.2250738585072014e-308", 0x0010000000000000 },
		{ "2.2250738585072011e-308", 0x000fffffffffffff },
		{ "2.225073858507201e-308", 0x000fffffffffffff },
		{ "4.4501477170144023e-308", 0x001fffffffffffff },
		{ "5e-324", 0x0000000000000001 },
		{ "1e-323", 0x0000000000000002 },
		{ "1.2345678901234567e-310", 0x000016b9f4d3cd48 },
		{ "9.5e-320", 0x0000000000004b1c },
		{ "3e-324", 0x0000000000000001 },
		{ "6.02214076e23", 0x44dfe185ca57c517 },
		{ "6.62607015E-34", 0x390b860bde023111 },
		{ "7.2057594037927933e16", 0x4370000000000000 },
		{ "9223372036854775807e-5", 0x42d4f8b588e368f1 },
		{ "1448997445238699e-1", 0x42e07923399ccbbd },
		{ "0.500000000000000166533453693773481063544750213623046875", 0x3fe0000000000002 },
		{ "3.518437208883201171875e13", 0x42c0000000000002 },
		{ "62.5364939768271845828", 0x404f44abd5aa7ca4 },
		{ "8.10109172351e-10", 0x3e0bd5cbaef0fd0c },
		{ "1.50000000000000011102230246251565", 0x3ff8000000000000 },
		{ "358416272e-33", 0x3adbbb2a68c9d0b9 },
		{ "104110013277974872254e-225", 0x1560b661a31987ae },
		{ "0.12345678", 0x3fbf9add1091c895 },
		{ "12345678.12345678", 0x41678c29c3f35ba2 },
		{ "0.123456789012345678", 0x3fbf9add3746f65f },
		{ "1234567890123456789e-19", 0x3fbf9add3746f65f },
	};
	foreach (e : EXPECTED) test::eq(bitcast(e.text.to_double()!!, ulong), e.bits);
}

fn void test_float_correctly_rounded() @test
{
	const ExpectedBits[*] EXPECTED = {
		{ "0.1", 0x3dcccccd },
		{ "-123.456", 0xc2f6e979 },
		{ "16777215", 0x4b7fffff },
		{ "16777217", 0x4b800000 },
		{ "16777219", 0x4b800002 },
		{ "16777217.0", 0x4b800000 },
		{ "16777217.00000000000000000001", 0x4b800001 },
		{ "1e10", 0x501502f9 },
		{ "1e11", 0x51ba43b7 },
		{ "1e-10", 0x2edbe6ff },
		{ "1e-11", 0x2d2febff },
		{ "3.4028235e38", 0x7f7fffff },
		{ "-3.4028235e38", 0xff7fffff },
		{ "3.4028234e38", 0x7f7fffff },
		{ "1.17549435e-38", 0x00800000 },
		{ "1.1754942e-38", 0x007fffff },
		{ "1.1754944e-38", 0x00800000 },
		{ "1e-45", 0x00000001 },
		{ "1.5e-45", 0x00000001 },
		{ "1e-44", 0x00000007 },
		{ "7.0064923216240854e-46", 0x00000001 },
		{ "7.1e-46", 0x00000001 },
		{ "5.877471754e-39", 0x00400000 },
		{ "0.000000059604644775390625", 0x33800000 },
		{ "1.00000017881393421514957253748434595763683319091796875001", 0x3f800001 },
		{ "1.00000017881393432617187499", 0x3f800001 },
		{ "8.589973e9", 0x50000026 },
		{ "0.12345678", 0x3dfcd6e9 },
		{ "9999999999999999999", 0x5f0ac723 },
		{ "12345678901234567890123456789", 0x6e1f906d },
		{ "1.2345678901234567e-40", 0x00015826 },
		{ "340282346638528859811704183484516925440", 0x7f7fffff },
		{ "4.7019774032891500318749461488889827112746622270883500860350068251e-38", 0x01800000 },
		{ "33554435", 0x4c000001 },
		{ "1.0000000596046448", 0x3f800001 },
		{ "1.0000000596046447", 0x3f800000 },
	};
	foreach (e : EXPECTED) test::eq(bitcast(e.text.to_float()!!, uint), (uint)e.bits);
}

// Every length and point position, with exact strings on the heap so that sanitizers can find overreads.
fn void test_decimal_lengths() @test
{
	const String DIGITS = "1234567890123456789012345678";
	for (int len = 1; len <= DIGITS.len; len++)
	{
		for (int point = 0; point <= len; point++) @pool()
		{
			String s = string::tformat("%s.%s", DIGITS[:point], DIGITS[point:len - point]);
			String moved = string::tformat("%se-%d", DIGITS[:len], len - point);
			char[] exact = mem::new_array(char, s.len);
			defer mem::free(exact);
			exact[..] = s[..];
			test::eq(((String)exact).to_double()!!, moved.to_double()!!);
			test::eq(((String)exact).to_float()!!, moved.to_float()!!);
		};
	}
}

// A leading '+' always takes the general conversion.
fn void test_decimal_matches_general_conversion() @test
{
	char[64] buf;
	ulong random = 1;
	for (int exponent = -342; exponent <= 308; exponent++)
	{
		for (int i = 0; i < 20; i++)
		{
			random = random * 6364136223846793005 + 1442695040888963407;
			// Use everything from 19 digits down to a few.
			String s = string::bformat(&buf, "+%de%d", random >> (1 + i * 3), exponent);
			if (try expected = s.to_double()) test::eq(bitcast(s[1..].to_double()!!, ulong), bitcast(expected, ulong));
			if (exponent < -65 || exponent > 38) continue;
			if (try expected = s.to_float()) test::eq(bitcast(s[1..].to_float()!!, uint), bitcast(expected, uint));
		}
	}
}

fn void test_decimal_malformed() @test
{
	String[*] malformed = {
		"", " ", ".", "-", "-.", "--1", "1.2.3", "1x", "1-", "1e", "1e+", "1e-", "e5", ".e5", "1e5x", "1e5.0",
		"1.2345678x", "1.23456789:", "1.2345678/", "1.234567:8", "1.234567/8", "1/2", "1:2", "1.12345678.1", "1e--5", "1_0"
	};
	foreach (s : malformed)
	{
		test::@error(s.to_double(), string::MALFORMED_FLOAT);
		test::@error(s.to_float(), string::MALFORMED_FLOAT);
	}
}

fn void test_decimal_range() @test
{
	foreach (s : (String[]){ "1e309", "-1e309", "2e308", "1e335", "1e400", "1e99999", "1e999999999", "1e4294967297", "12345678901234567890e300" })
	{
		test::@error(s.to_double(), string::FLOAT_OUT_OF_RANGE);
		test::@error(s.to_float(), string::FLOAT_OUT_OF_RANGE);
	}
	test::@error("1e39".to_float(), string::FLOAT_OUT_OF_RANGE);
	test::@error("1e-99999".to_double(), string::FLOAT_OUT_OF_RANGE);
	test::eq(bitcast("0e999".to_double()!!, ulong), 0ul);
	test::eq(bitcast("-0.000e5".to_double()!!, ulong), 1ul << 63);
	test::eq(bitcast("-0".to_float()!!, uint), 1u << 31);
	test::eq(" 1.5 ".to_double()!!, 1.5);
	test::eq("\t-1.5\r\n".to_float()!!, -1.5f);
	test::eq("+1.5".to_double()!!, 1.5);
	test::eq("1E+2".to_double()!!, 100.0);
}

// Exact ties round to even, also when the digits end with many zeros.
fn void test_ties_with_trailing_zeros() @test
{
	test::eq(bitcast("9007199254740993.0000000000000000000".to_double()!!, ulong), 0x4340000000000000ul);
	test::eq(bitcast("-9007199254740993.0000000000000000000".to_double()!!, ulong), 0xc340000000000000ul);
	test::eq(bitcast("9007199254740995.0000000000000000000".to_double()!!, ulong), 0x4340000000000002ul);
	test::eq(bitcast("10956981068598625.0000000000000000000".to_double()!!, ulong), 0x434376a87a33c6b0ul);
}

fn void test_float_ties_with_trailing_zeros() @test
{
	test::eq(bitcast("16777217.0000000000000000000000".to_float()!!, uint), 0x4b800000u);
	test::eq(bitcast("-16777217.0000000000000000000000".to_float()!!, uint), 0xcb800000u);
	test::eq(bitcast("16777219.0000000000000000000000".to_float()!!, uint), 0x4b800002u);
	test::eq(bitcast("2.858780590709145600000000e+16".to_float()!!, uint), 0x5acb20eau);
}

// Just above the middle between two subnormals, the sign must not matter.
fn void test_negative_subnormal_rounding() @test
{
	test::eq(bitcast("2.1019476964872256064e-45".to_float()!!, uint), 0x00000002u);
	test::eq(bitcast("-2.1019476964872256064e-45".to_float()!!, uint), 0x80000002u);
}
