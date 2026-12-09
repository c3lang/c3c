import std::math::uuid;
import std::time;
import std::thread;

fn Time truncate_to_milliseconds(Time t)
{
	long t_ns = (long)t;
	return (Time)(t_ns - t_ns % 1000);
}

fn void test_generate_v4() @test
{
	for (int i = 0; i < 10; i += 1)
	{
		Uuid id = uuid::generate_v4();
		test::@check(id.variant_is_rfc9562());
		test::eq(id.version(), 4);
	}
}

fn void test_generate_v7() @test
{
	Uuid[20] uuids @noinit;
	foreach (&id : uuids)
	{
		Time time_before = time::now();
		*id = uuid::generate_v7();
		Time time_after = time::now();
		test::@check(id.variant_is_rfc9562());
		test::eq(id.version(), 7);
		test::ge(id.time_v7(), truncate_to_milliseconds(time_before));
		test::le(id.time_v7(), time_after);
		thread::sleep_ms(1);
	}

	for (int i = 0; i < uuids.len - 1; i += 1)
	{
		test::lt(uuids[i].time_v7(), uuids[i + 1].time_v7());
		test::lt(uuids[i], uuids[i + 1]);
	}
}

fn void other_variants() @test
{
	test::@check(!uuid::NIL.variant_is_rfc9562());
	test::eq(uuid::NIL.variant(), 0);

	test::@check(!uuid::MAX.variant_is_rfc9562());
	test::eq(uuid::MAX.variant(), 255);

	Uuid microsoft_guid = uuid::NIL;
	microsoft_guid[8] = 0b1100_0000;
	test::@check(!microsoft_guid.variant_is_rfc9562());
	test::eq(microsoft_guid.variant(), 0b1100_0000);
}

fn void get_timestamp_from_v7_uuid() @test
{
	// Example UUID v7 from RFC 9562, appendix A.6
	Uuid uuid1 = (Uuid)x"017F22E279B07CC398C4DC0C0C07398F";
	TzDateTime expected_timestamp = std::time::datetime::at_tz(
		2022,
		Month.FEBRUARY,
		22,
		14,
		22,
		22,
		gmt_offset: -5 * 60 * 60
	);
	test::eq(uuid1.time_v7(), expected_timestamp.to_time());
}

fn void v7_ordering_operators() @test
{
	Uuid uuid1 = (Uuid)x"017F22E279B07CC398C4DC0C0C07398F";
	Uuid uuid2 = uuid1;
	uuid2[3] += 1;

	test::@check(uuid1.version() == 7);
	test::@check(uuid2.version() == 7);

	test::@check(uuid1 < uuid2);
	test::@check(!(uuid1 >= uuid2));
	test::@check(uuid1 <= uuid2);
	test::@check(!(uuid1 > uuid2));
	test::@check(uuid1 != uuid2);
	test::@check(!(uuid1 == uuid2));

	test::@check(uuid2 > uuid1);
	test::@check(!(uuid2 <= uuid1));
	test::@check(uuid2 >= uuid1);
	test::@check(!(uuid2 < uuid1));
	test::@check(uuid2 != uuid1);
	test::@check(!(uuid2 == uuid1));

	test::@check(uuid1 == uuid1);
	test::@check(!(uuid1 != uuid1));
	test::@check(uuid1 >= uuid1);
	test::@check(!(uuid1 < uuid1));
	test::@check(uuid1 <= uuid1);
	test::@check(!(uuid1 > uuid1));
}

fn void to_string() @test => @pool()
{
	Uuid uuid1      = (Uuid)x"919108f752d143209bacf847db4148a8";
	String expected = "919108f7-52d1-4320-9bac-f847db4148a8";
	test::eq(uuid1.to_string(tmem), expected);
}

fn void from_string_ok() @test
{
	String input  = "919108f7-52d1-4320-9bac-f847db4148a8";
	Uuid expected = (Uuid)x"919108f752d143209bacf847db4148a8";
	Uuid result   = uuid::from_string(input)!!;
	test::eq(result, expected);
}

fn void from_string_fail() @test
{
	// Too short
	Uuid? result = uuid::from_string("919108f7-52d1-4320-9bac-f847db4148a");
	test::@error(result, uuid::INVALID_UUID_STRING);

	// Too long
	result = uuid::from_string("919108f7-52d1-4320-9bac-f847db4148a81");
	test::@error(result, uuid::INVALID_UUID_STRING);

	// No dashes
	result = uuid::from_string("919108f7 52d1 4320 9bac f847db4148a8");
	test::@error(result, uuid::INVALID_UUID_STRING);

	// Non-hex character
	result = uuid::from_string("919108f7-52d1-43g0-9bac-f847db4148a");
	test::@error(result, uuid::INVALID_UUID_STRING);
}