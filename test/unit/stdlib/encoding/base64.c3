module encoding::base64_test @test;
import std::encoding::base64;

// https://www.rfc-editor.org/rfc/rfc4648#section-10

struct TestCase
{
    char[] in;
    char[] out;
}
import std;

fn void encode()
{
    TestCase[] tcases = {
        { "", "" },
        { "f", "Zg==" },
        { "fo", "Zm8=" },
        { "foo", "Zm9v" },
        { "foob", "Zm9vYg==" },
        { "fooba", "Zm9vYmE=" },
        { "foobar", "Zm9vYmFy" },
        { "test", "dGVzdA==" },
    };
    foreach (tc : tcases)
    {
        @pool()
        {

            sz n = base64::encode_len(tc.in.len, base64::DEFAULT_PAD);
            char[64] buf;
            char[] res = base64::encode_into(buf[:n], tc.in);
            assert(res == tc.out);
        };
    }
}

fn void encode_nopadding()
{
    TestCase[] tcases = {
        { "", "" },
        { "f", "Zg" },
        { "fo", "Zm8" },
        { "foo", "Zm9v" },
        { "foob", "Zm9vYg" },
        { "fooba", "Zm9vYmE" },
        { "foobar", "Zm9vYmFy" },
        { "test", "dGVzdA" },
    };
    foreach (tc : tcases)
    {
        sz n = base64::encode_len(tc.in.len, base64::NO_PAD);
        char[64] buf;
        base64::encode_into(buf[:n], tc.in, padding: base64::NO_PAD);
        assert(buf[:n] == tc.out);
    }
}

fn void decode()
{
    TestCase[] tcases = {
        { "", "" },
        { "Zg==", "f" },
        { "Zm8=", "fo" },
        { "Zm9v", "foo" },
        { "Zm9vYg==", "foob" },
        { "Zm9vYmE=", "fooba" },
        { "Zm9vYmFy", "foobar" },
        { "Zm9vYmFy", "foobar" },
        { "dGVzdA==", "test" },
    };
    foreach (tc : tcases)
    {
        sz n = base64::decode_len(tc.in.len, base64::DEFAULT_PAD)!!;
        char[64] buf;
        char[] res = base64::decode_into(buf[:n], tc.in)!!;
        assert(res == tc.out);
    }
}

fn void decode_nopadding()
{
    TestCase[] tcases = {
        { "", "" },
        { "Zg", "f" },
        { "Zm8", "fo" },
        { "Zm9v", "foo" },
        { "Zm9vYg", "foob" },
        { "Zm9vYmE", "fooba" },
        { "Zm9vYmFy", "foobar" },
        { "dGVzdA", "test" },
    };
    foreach (tc : tcases)
    {
        sz n = base64::decode_len(tc.in.len, base64::NO_PAD)!!;
        char[64] buf;
        char[] res = base64::decode_into(buf[:n], tc.in, base64::NO_PAD)!!;
        assert(res == tc.out);
    }
}

fn void urlencode()
{
	TestCase[] tcases = {
		{ x"14fb9c03d97e", "FPucA9l-"},
	};

	@pool()
	{
		sz n;
		char[] got;
		char[64] buf;
		foreach (t : tcases)
		{
			char[] res = base64::encode_into(buf[..], t.in, alphabet: &base64::URL);
			assert (res == t.out, "got: %s, want: %s", (String)res, (String)t.out);

			res = base64::decode_into(buf[..], t.out, alphabet: &base64::URL)!!;
			assert (res == t.in, "got: %s, want: %s", (String)res, (String)t.in);

		}
	};
}

module encoding::base64_test;
import std::encoding;

// Texts that differ only in the unused low bits of the last character must be refused.
fn void assert_trailing_bits(String text, char padding = base64::DEFAULT_PAD, Base64Alphabet* alphabet = &base64::STANDARD) @private
{
	char[64] buf;
	char[]? res = base64::decode_into(buf[..], text, padding, alphabet);
	if (catch e = res)
	{
		assert(e == encoding::INVALID_TRAILING_BITS, "%s: wrong fault %s", text, e);
		return;
	}
	unreachable();
}

fn void decode_trailing_bits() @test
{
	// 2-char tail: low 4 bits of the last char must be zero
	assert_trailing_bits("Zh==");
	assert_trailing_bits("Zv==");
	// 3-char tail: low 2 bits of the last char must be zero
	assert_trailing_bits("Zm9=");
	assert_trailing_bits("Zm+=");
	assert_trailing_bits("Zm/=");
}

fn void decode_trailing_bits_nopadding() @test
{
	assert_trailing_bits("Zh", base64::NO_PAD);
	assert_trailing_bits("Zv", base64::NO_PAD);
	assert_trailing_bits("Zm9", base64::NO_PAD);
	assert_trailing_bits("Zm+", base64::NO_PAD);
	assert_trailing_bits("Zm/", base64::NO_PAD);
}

// The case from issue #3694
fn void decode_trailing_bits_url() @test
{
	char[64] buf;
	char[] res = base64::decode_into(buf[..], "-_8", base64::NO_PAD, &base64::URL)!!;
	assert(res == x"fbff");

	assert_trailing_bits("-_9", base64::NO_PAD, &base64::URL);
	assert_trailing_bits("-_-", base64::NO_PAD, &base64::URL);
	assert_trailing_bits("-__", base64::NO_PAD, &base64::URL);
}

// Every possible last character, for both tail lengths.
fn void decode_trailing_bits_exhaustive() @test
{
	foreach (i, c : base64::STD_ALPHABET)
	{
		char[64] buf;
		char[2] t2 = { 'Z', c };
		char[3] t3 = { 'Z', 'm', c };

		char[]? r2 = base64::decode_into(buf[..], t2[..], base64::NO_PAD);
		bool ok2 = true;
		if (catch r2) ok2 = false;
		assert(ok2 == ((i & 0xF) == 0), "2-char tail, last char '%c'", c);

		char[]? r3 = base64::decode_into(buf[..], t3[..], base64::NO_PAD);
		bool ok3 = true;
		if (catch r3) ok3 = false;
		assert(ok3 == ((i & 0x3) == 0), "3-char tail, last char '%c'", c);
	}
}

// Whatever encode produces must always decode back.
fn void roundtrip() @test
{
	char[32] src;
	foreach (i, &b : src) *b = (char)(i * 37 + 11);
	foreach (char padding : { base64::DEFAULT_PAD, base64::NO_PAD })
	{
		foreach (Base64Alphabet* alphabet : { &base64::STANDARD, &base64::URL })
		{
			for (sz n = 0; n <= src.len; n++)
			{
				@pool()
				{
					String enc = base64::encode(tmem, src[:n], padding, alphabet);
					char[] dec = base64::decode(tmem, enc, padding, alphabet)!!;
					assert(dec == src[:n], "roundtrip failed for length %d", n);
				};
			}
		}
	}
}