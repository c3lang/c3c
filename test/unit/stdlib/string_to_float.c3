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
