module decimal_test @test;
import std::math::decimal, std::math;

alias Money = Decimal{10, 2};
alias Small = Decimal{3, 2};
alias Whole = Decimal{3, 0};
alias Rate = Decimal{1, 4};
alias Frac = Decimal{0, 2};
alias Big = Decimal{20, 18};
alias Int38 = Decimal{38, 0};
alias Frac38 = Decimal{0, 38};
alias Cents3 = Decimal{3, 3};

macro str(d) => d.tto_string();

macro Money money(String s) => decimal::parse(s)!!;
macro Small small(String s) => decimal::parse(s)!!;
macro Whole whole(String s) => decimal::parse(s)!!;
macro Big big(String s) => decimal::parse(s)!!;
macro Small rsmall(String s, DecimalRounding m) => decimal::parse_rounded(s, m)!!;

fn void storage_type()
{
	test::eq(Money::size, 8);
	test::eq(Decimal{9, 9}::size, 8);
	test::eq(Decimal{9, 10}::size, 16);
	test::eq(Int38::size, 16);
}

fn void constants()
{
	Small max = decimal::MAX;
	Small min = decimal::MIN;
	Small zero = decimal::ZERO;
	test::eq(str(max), "999.99");
	test::eq(str(min), "-999.99");
	test::eq(str(zero), "0.00");
	Int38 max38 = decimal::MAX;
	test::eq(str(max38), "99999999999999999999999999999999999999");
	Frac38 fmax = decimal::MAX;
	test::eq(str(fmax), "0.99999999999999999999999999999999999999");
}

fn void parse_and_format()
{
	test::eq(str(small("12.34")), "12.34");
	test::eq(str(small("-0.50")), "-0.50");
	test::eq(str(small("+1.5")), "1.50");
	test::eq(str(small("007.10")), "7.10");
	test::eq(str(small("-0")), "0.00");
	test::eq(str(small("-0.00")), "0.00");
	test::eq(str(small("1.2300")), "1.23");
	test::eq(str(small("999.99")), "999.99");
	test::eq(str(small("0001")), "1.00");
	test::eq(small("12.34").raw, 1234);
	test::eq(str(whole("123")), "123");
	test::eq(str(whole("12.000")), "12");
	Frac f = decimal::parse("-0.05")!!;
	test::eq(str(f), "-0.05");
	Frac38 f38 = decimal::parse("0.00000000000000000000000000000000000001")!!;
	test::eq(f38.raw, 1);
	test::eq(str(big("-12345678901234567890.123456789012345678")), "-12345678901234567890.123456789012345678");
	test::eq(string::tformat("[%s]", small("-1.05")), "[-1.05]");
}

fn void parse_errors()
{
	String[] bad = { "", "-", "+", ".", ".5", "5.", "-.5", "1e3", " 1", "1 ", "1_000", "1,5", "--1", "+-1",
	                 "1.2.3", "1..2", "inf", "nan", "0x10", "١" };
	foreach (s : bad)
	{
		Small? d = decimal::parse(s);
		if (catch err = d)
		{
			test::eq(err, decimal::MALFORMED_DECIMAL);
			continue;
		}
		test::eq(s, "should have failed");
	}
	Small? d;
	test::@error(d = decimal::parse("1000"), math::OVERFLOW);
	test::@error(d = decimal::parse("-1000.00"), math::OVERFLOW);
	test::@error(d = decimal::parse("1.234"), decimal::INEXACT);
	test::@error(d = decimal::parse("1.2301"), decimal::INEXACT);
	// Range errors win over INEXACT, syntax errors over both.
	test::@error(d = decimal::parse("1000.001"), math::OVERFLOW);
	test::@error(d = decimal::parse("1000.001x"), decimal::MALFORMED_DECIMAL);
	Frac? f;
	test::@error(f = decimal::parse("1.00"), math::OVERFLOW);
	Whole? w;
	test::@error(w = decimal::parse("12.5"), decimal::INEXACT);
}

fn void parse_rounded()
{
	String[] inputs = { "2.5", "-2.5", "2.4", "-2.4", "2.6", "-2.6", "3.5", "-3.5", "2.50000000000001", "-2.49999999999999", "2", "0.1", "-0.1" };
	// TO_ZERO, AWAY_FROM_ZERO, CEILING, FLOOR, HALF_EVEN, HALF_AWAY_FROM_ZERO, HALF_TO_ZERO, HALF_CEILING, HALF_FLOOR
	String[9][] expected = {
		{ "2", "3", "3", "2", "2", "3", "2", "3", "2" },
		{ "-2", "-3", "-2", "-3", "-2", "-3", "-2", "-2", "-3" },
		{ "2", "3", "3", "2", "2", "2", "2", "2", "2" },
		{ "-2", "-3", "-2", "-3", "-2", "-2", "-2", "-2", "-2" },
		{ "2", "3", "3", "2", "3", "3", "3", "3", "3" },
		{ "-2", "-3", "-2", "-3", "-3", "-3", "-3", "-3", "-3" },
		{ "3", "4", "4", "3", "4", "4", "3", "4", "3" },
		{ "-3", "-4", "-3", "-4", "-4", "-4", "-3", "-3", "-4" },
		{ "2", "3", "3", "2", "3", "3", "3", "3", "3" },
		{ "-2", "-3", "-2", "-3", "-2", "-2", "-2", "-2", "-2" },
		{ "2", "2", "2", "2", "2", "2", "2", "2", "2" },
		{ "0", "1", "1", "0", "0", "0", "0", "0", "0" },
		{ "0", "-1", "0", "-1", "0", "0", "0", "0", "0" },
	};
	foreach (i, s : inputs)
	{
		for (int m = 0; m < 9; m++)
		{
			Whole w = decimal::parse_rounded(s, DecimalRounding::from_ordinal(m))!!;
			test::eq(str(w), expected[i][m]);
		}
	}
	Whole? w;
	test::@error(w = decimal::parse_rounded("2.5", EXACT), decimal::INEXACT);
	Small? d;
	test::@error(d = decimal::parse_rounded("999.995", HALF_EVEN), math::OVERFLOW);
	test::eq(str(rsmall("999.994999", HALF_EVEN)), "999.99");
	test::eq(str(rsmall("-0.001", FLOOR)), "-0.01");
	test::eq(str(rsmall("-0.001", CEILING)), "0.00");
	test::eq(str(rsmall("0.125", HALF_EVEN)), "0.12");
	test::eq(str(rsmall("0.135", HALF_EVEN)), "0.14");
	test::eq(str(rsmall("0.1250000000000000000000000000000000000000000000000001", HALF_EVEN)), "0.13");
}

fn void from_int_and_raw()
{
	Small s = decimal::from_int(-12)!!;
	test::eq(str(s), "-12.00");
	Small? f;
	test::@error(f = decimal::from_int(1000), math::OVERFLOW);
	test::@error(f = decimal::from_int(int128::min), math::OVERFLOW);
	test::@error(f = decimal::from_raw(100000), math::OVERFLOW);
	test::@error(f = decimal::from_raw(int128::min), math::OVERFLOW);
	s = decimal::from_raw(-99999)!!;
	test::eq(str(s), "-999.99");
	Int38 i = decimal::from_int(-10000000000000000000000000000000000000)!!;
	test::eq(str(i), "-10000000000000000000000000000000000000");
}

fn void validity()
{
	Small s = { 100000 };
	assert(!s.is_valid());
	s.raw = -99999;
	assert(s.is_valid());
}

fn void add_sub()
{
	test::eq(str(small("1.25") + small("2.50")), "3.75");
	test::eq(str(small("1.25") - small("2.50")), "-1.25");
	test::eq(str(-small("1.25")), "-1.25");
	Small x = small("1");
	x += small("0.5");
	x -= small("2");
	test::eq(str(x), "-0.50");
	Small max = decimal::MAX;
	Small min = decimal::MIN;
	Small? r;
	test::@error(r = max.add(small("0.01")), math::OVERFLOW);
	test::@error(r = min.sub(small("0.01")), math::OVERFLOW);
	test::eq(str(max.add(min)!!), "0.00");
	test::eq(str(max.sat_add(max)), "999.99");
	test::eq(str(min.sat_sub(max)), "-999.99");
	test::eq(str(min.sat_add(max)), "0.00");
}

fn void add_38_digits()
{
	Int38 max = decimal::MAX;
	Int38 min = decimal::MIN;
	Int38 one = decimal::from_int(1)!!;
	Int38? r;
	test::@error(r = max.add(max), math::OVERFLOW);
	test::@error(r = min.add(min), math::OVERFLOW);
	test::@error(r = min.sub(max), math::OVERFLOW);
	test::eq(max.sat_add(max), max);
	test::eq(min.sat_sub(max), min);
	test::eq(max.wrapping_add(one), min);
	test::eq(min.wrapping_sub(one), max);
	test::eq(max.wrapping_add(max), -one);
}

fn void wrapping_is_modular()
{
	Whole max = decimal::MAX;
	Whole min = decimal::MIN;
	Whole one = whole("1");
	test::eq(max.wrapping_add(one), min);
	test::eq(min.wrapping_sub(one), max);
	// Associative, unlike dropping high digits.
	Whole a = max.wrapping_add(one).wrapping_add(-one);
	Whole b = max.wrapping_add(one.wrapping_add(-one));
	test::eq(a, b);
	test::eq(str(whole("500").wrapping_mul_int(4)), "1");
	test::eq(str(whole("-500").wrapping_mul_int(4)), "-1");
	test::eq(str(whole("999").wrapping_mul_int(int128::max)), str(whole("999").wrapping_mul_int(int128::max % 1999)));
}

fn void compare()
{
	assert(small("1.5") < small("2"));
	assert(small("-2") < small("-1.99"));
	assert(small("1.5") == small("1.50"));
	assert(small("1.5") != small("1.51"));
	assert(small("2") >= small("2"));
	test::eq(small("1").compare_to(small("2")), -1);
	test::eq(small("2").compare_to(small("2")), 0);
	test::eq(small("3").compare_to(small("2")), 1);
	test::eq(small("-3").sign(), -1);
	test::eq(small("0").sign(), 0);
	test::eq(small("0.01").sign(), 1);
	test::eq(str(small("-3.5").abs()), "3.50");
	assert(small("0").is_zero());
	assert(small("-0.01").is_negative());
	test::eq(small("1.5").hash(), small("1.50").hash());
	test::eq(small("1").frac_digits(), 2);
	test::eq(small("1").int_digits(), 3);
}

fn void mul_int()
{
	test::eq(str(money("19.99").mul_int(3)!!), "59.97");
	test::eq(str(money("19.99").mul_int(-3)!!), "-59.97");
	Small? r;
	test::@error(r = small("500").mul_int(2), math::OVERFLOW);
	test::@error(r = small("0.01").mul_int(int128::min), math::OVERFLOW);
	test::eq(str(small("0").mul_int(int128::min)!!), "0.00");
	test::eq(str(small("500").sat_mul_int(2)), "999.99");
	test::eq(str(small("500").sat_mul_int(-2)), "-999.99");
	Int38 big38 = decimal::MAX;
	test::eq(big38.sat_mul_int(int128::max), big38);
}

fn void div_int()
{
	test::eq(str(money("100").div_int(3, HALF_EVEN)!!), "33.33");
	test::eq(str(money("-100").div_int(3, FLOOR)!!), "-33.34");
	test::eq(str(money("-100").div_int(-3, CEILING)!!), "33.34");
	test::eq(str(money("0.05").div_int(2, HALF_EVEN)!!), "0.02");
	test::eq(str(money("0.15").div_int(2, HALF_EVEN)!!), "0.08");
	Money? r;
	test::@error(r = money("1").div_int(0, HALF_EVEN), decimal::DIVISION_BY_ZERO);
	test::@error(r = money("1").div_int(3, EXACT), decimal::INEXACT);
	test::eq(str(money("1").div_int(int128::min, AWAY_FROM_ZERO)!!), "-0.01");
}

fn void mul()
{
	Rate rate = decimal::parse("0.2500")!!;
	test::eq(str(money("64.97").mul(rate, HALF_EVEN)!!), "16.24");
	test::eq(str(money("64.98").mul(rate, HALF_EVEN)!!), "16.24");
	test::eq(str(money("64.98").mul(rate, HALF_AWAY_FROM_ZERO)!!), "16.25");
	test::eq(str(money("-64.98").mul(rate, HALF_AWAY_FROM_ZERO)!!), "-16.25");
	test::eq(str(money("-64.98").mul(rate, HALF_CEILING)!!), "-16.24");
	test::eq(str(money("1.50").mul(money("2.00"), EXACT)!!), "3.00");
	Money? r;
	test::@error(r = money("1.05").mul(money("0.5"), EXACT), decimal::INEXACT);
	Small? s;
	test::@error(s = small("100").mul(small("10"), HALF_EVEN), math::OVERFLOW);
	test::eq(str(small("100").sat_mul(small("-10"), HALF_EVEN)), "-999.99");
	test::eq(str(small("100").wrapping_mul(small("10"), HALF_EVEN)), "-999.99");
	test::eq(str(small("100").wrapping_mul(small("10.01"), HALF_EVEN)), "-998.99");
}

fn void mul_to_rounds_once()
{
	Decimal{8, 4} price = decimal::parse("0.0165")!!;
	Decimal{6, 3} qty = decimal::parse("0.300")!!;
	// Two roundings: 0.00495 -> 0.0050 -> 0.01
	test::eq(str(price.mul(qty, HALF_AWAY_FROM_ZERO)!!.rescale(Money, HALF_AWAY_FROM_ZERO)!!), "0.01");
	// One rounding: 0.00495 -> 0.00
	test::eq(str(price.mul_to(Money, qty, HALF_AWAY_FROM_ZERO)!!), "0.00");
	// The target can have more digits than both operands.
	test::eq(str(small("1.25").mul_to(Decimal{2, 6}, small("0.25"), EXACT)!!), "0.312500");
	// Intermediate wouldn't fit in self's type.
	Decimal{4, 4} unit = decimal::parse("9999.9999")!!;
	test::eq(str(unit.mul_to(Money, whole("999"), HALF_EVEN)!!), "9989999.90");
}

fn void div()
{
	Money a = money("1");
	Money b = money("3");
	test::eq(str(a.div(b, HALF_EVEN)!!), "0.33");
	test::eq(str(a.div(b, CEILING)!!), "0.34");
	test::eq(str((-a).div(b, CEILING)!!), "-0.33");
	test::eq(str(a.div_to(Decimal{2, 8}, b, HALF_EVEN)!!), "0.33333333");
	test::eq(str(money("2").div(b, HALF_EVEN)!!), "0.67");
	test::eq(str(money("10").div((Rate){ 2500 }, EXACT)!!), "40.00");
	Money? r;
	test::@error(r = a.div((Money){}, HALF_EVEN), decimal::DIVISION_BY_ZERO);
	test::@error(r = a.div(b, EXACT), decimal::INEXACT);
	Small? s;
	test::@error(s = small("999.99").div(small("0.01"), HALF_EVEN), math::OVERFLOW);
}

fn void wide_arithmetic()
{
	Frac38 a = decimal::parse("0.99999999999999999999999999999999999999")!!;
	test::eq(str(a.mul(a, TO_ZERO)!!), "0.99999999999999999999999999999999999998");
	test::eq(str(a.mul(a, AWAY_FROM_ZERO)!!), "0.99999999999999999999999999999999999999");
	Frac38 half = decimal::parse("0.5")!!;
	test::eq(str(half.mul(half, EXACT)!!), "0.25000000000000000000000000000000000000");
	Frac38 tiny = decimal::parse("0.00000000000000000000000000000000000001")!!;
	test::eq(str(tiny.mul(tiny, CEILING)!!), "0.00000000000000000000000000000000000001");
	test::eq(str(tiny.mul(tiny, HALF_EVEN)!!), "0.00000000000000000000000000000000000000");
	Int38 i = decimal::MAX;
	test::eq(str(i.mul(a, TO_ZERO)!!), "99999999999999999999999999999999999998");
	test::eq(str(tiny.div(a, HALF_EVEN)!!), "0.00000000000000000000000000000000000001");
	test::eq(str(half.div(a, HALF_EVEN)!!), "0.50000000000000000000000000000000000001");
	Int38 three = decimal::from_int(3)!!;
	test::eq(str(half.div(three, HALF_EVEN)!!), "0.16666666666666666666666666666666666667");
	Frac38? fr;
	test::@error(fr = i.div_to(Frac38, i, EXACT), math::OVERFLOW);
	Int38? r;
	test::@error(r = i.div(tiny, HALF_EVEN), math::OVERFLOW);
	test::eq(str(three.div_to(Whole, i, HALF_EVEN)!!), "0");
	// Divisor b * 10^38 needs more than 128 bits.
	Int38 four = decimal::from_int(4)!!;
	test::eq(str(a.div_to(Whole, four, CEILING)!!), "1");
	test::eq(str(a.div_to(Whole, four, HALF_EVEN)!!), "0");
	test::eq(str(a.div_to(Whole, i, AWAY_FROM_ZERO)!!), "1");
	test::eq(str(a.div_to(Whole, i, HALF_AWAY_FROM_ZERO)!!), "0");
	test::eq(str(half.div_to(Small, four, HALF_EVEN)!!), "0.12");
	test::eq(str(half.div_to(Small, four, HALF_CEILING)!!), "0.13");
	test::eq(str((-half).div_to(Small, four, HALF_CEILING)!!), "-0.12");
	test::eq(str((-half).div_to(Small, four, HALF_FLOOR)!!), "-0.13");
}

fn void rescale()
{
	test::eq(str(small("12.34").rescale(Money, EXACT)!!), "12.34");
	test::eq(str(small("12.34").rescale(Decimal{5, 6}, EXACT)!!), "12.340000");
	test::eq(str(small("12.35").rescale(Whole, HALF_EVEN)!!), "12");
	test::eq(str(small("-12.50").rescale(Whole, HALF_EVEN)!!), "-12");
	test::eq(str(small("-12.50").rescale(Whole, HALF_FLOOR)!!), "-13");
	Whole? w;
	test::@error(w = small("12.35").rescale(Whole, EXACT), decimal::INEXACT);
	test::@error(w = money("1000").rescale(Whole, EXACT), math::OVERFLOW);
	test::@error(w = small("999.5").rescale(Whole, HALF_EVEN), math::OVERFLOW);
	Frac38 f = decimal::parse("0.12345678901234567890123456789012345678")!!;
	test::eq(str(f.rescale(Money, HALF_EVEN)!!), "0.12");
	Frac38? f2;
	test::@error(f2 = money("1").rescale(Frac38, EXACT), math::OVERFLOW);
	test::eq(str(money("0.5").rescale(Frac38, EXACT)!!), "0.50000000000000000000000000000000000000");
}

fn void round_to()
{
	test::eq(str(money("12.35").round_to(1, HALF_EVEN)!!), "12.40");
	test::eq(str(money("12.25").round_to(1, HALF_EVEN)!!), "12.20");
	test::eq(str(money("-12.25").round_to(0, CEILING)!!), "-12.00");
	test::eq(str(money("12.25").round_to(2, EXACT)!!), "12.25");
	Small? s;
	test::@error(s = small("999.5").round_to(0, HALF_EVEN), math::OVERFLOW);
	test::@error(s = small("1.5").round_to(0, EXACT), decimal::INEXACT);
}

fn void round_to_step()
{
	Money nickel = money("0.05");
	test::eq(str(money("1.02").round_to_step(nickel, HALF_EVEN)!!), "1.00");
	test::eq(str(money("1.03").round_to_step(nickel, HALF_EVEN)!!), "1.05");
	test::eq(str(money("-1.03").round_to_step(-nickel, HALF_EVEN)!!), "-1.05");
	Cents3 step = decimal::parse("0.05")!!;
	Cents3 x = decimal::parse("1.075")!!;
	test::eq(str(x.round_to_step(step, HALF_EVEN)!!), "1.100");
	x = decimal::parse("1.025")!!;
	test::eq(str(x.round_to_step(step, HALF_EVEN)!!), "1.000");
	test::eq(str(x.round_to_step(step, HALF_AWAY_FROM_ZERO)!!), "1.050");
	test::eq(str(x.round_to_step(step, FLOOR)!!), "1.000");
	Small? s;
	test::@error(s = small("999.98").round_to_step(small("0.05"), HALF_EVEN), math::OVERFLOW);
	Money? m;
	test::@error(m = money("1").round_to_step(money("0"), HALF_EVEN), decimal::DIVISION_BY_ZERO);
}

fn void to_int()
{
	test::eq(money("12.50").to_int(HALF_EVEN)!!, 12);
	test::eq(money("13.50").to_int(HALF_EVEN)!!, 14);
	test::eq(money("-12.01").to_int(FLOOR)!!, -13);
	test::eq(money("-12.99").to_int(TO_ZERO)!!, -12);
	long? l;
	test::@error(l = money("1.5").to_int(EXACT), decimal::INEXACT);
	Int38 max = decimal::MAX;
	test::eq(max.to_int(EXACT)!!, max.raw);
}

fn void split()
{
	Money[3] parts;
	money("100").split(&parts);
	test::eq(str(parts[0]), "33.34");
	test::eq(str(parts[1]), "33.33");
	test::eq(str(parts[2]), "33.33");
	money("-0.02").split(&parts);
	test::eq(str(parts[0]), "-0.01");
	test::eq(str(parts[1]), "-0.01");
	test::eq(str(parts[2]), "0.00");
}

fn void allocate()
{
	Money[3] parts;
	money("100").allocate({ 1, 1, 1 }, &parts)!!;
	test::eq(str(parts[0]), "33.34");
	test::eq(str(parts[1]), "33.33");
	test::eq(str(parts[2]), "33.33");
	Money[2] two;
	money("0.01").allocate({ 1, 99 }, &two)!!;
	test::eq(str(two[0]), "0.00");
	test::eq(str(two[1]), "0.01");
	money("-0.05").allocate({ 30, 70 }, &two)!!;
	test::eq(str(two[0]), "-0.02");
	test::eq(str(two[1]), "-0.03");
	money("-0.05").allocate({ 31, 69 }, &two)!!;
	test::eq(str(two[0]), "-0.02");
	test::eq(str(two[1]), "-0.03");
	money("-0.05").allocate({ 29, 71 }, &two)!!;
	test::eq(str(two[0]), "-0.01");
	test::eq(str(two[1]), "-0.04");
	money("0.05").allocate({ 0, 1, 0 }, &parts)!!;
	test::eq(str(parts[0]), "0.00");
	test::eq(str(parts[1]), "0.05");
	test::eq(str(parts[2]), "0.00");
	money("1").allocate({ long::max, long::max, long::max }, &parts)!!;
	test::eq(str(parts[0]), "0.34");
	test::eq(str(parts[1]), "0.33");
	test::eq(str(parts[2]), "0.33");
	test::@error(money("1").allocate({ 0, 0, 0 }, &parts), decimal::DIVISION_BY_ZERO);
	Int38 max = decimal::MAX;
	Int38[3] wide;
	max.allocate({ 1, 2, long::max }, &wide)!!;
	test::eq(wide[0] + wide[1] + wide[2], max);
	Money[7] seven;
	money("1000.03").allocate({ 5, 1, 0, 3, 3, 2, 9 }, &seven)!!;
	Money sum = decimal::ZERO;
	foreach (p : seven) sum += p;
	test::eq(sum, money("1000.03"));
	test::eq(str(seven[2]), "0.00");
}

fn void parse_38_integer_digits()
{
	Int38? i;
	test::@error(i = decimal::parse("717297055343336597444473361747154729205"), math::OVERFLOW);
	test::@error(i = decimal::parse("-999999999999999999999999999999999999999999"), math::OVERFLOW);
	i = decimal::parse("000099999999999999999999999999999999999999");
	test::eq(str(i!!), "99999999999999999999999999999999999999");
}

fn void overflow_before_inexact()
{
	Decimal{30, 8} a = decimal::from_raw(66856454911599800647535274999935952921)!!;
	Frac38 b = decimal::from_raw(-19416221454692046530822919841943076175)!!;
	Decimal{2, 30}? r;
	test::@error(r = a.div_to(Decimal{2, 30}, b, EXACT), math::OVERFLOW);
	Small? s;
	test::@error(s = small("999.99").mul(rsmall("1.01", EXACT).rescale(Rate, EXACT)!!, EXACT), math::OVERFLOW);
	test::@error(s = small("0.05").mul(small("0.10"), EXACT), decimal::INEXACT);
}
