<*
 The String functions with vector implementations, tested both with and without the use of vectors.
*>
module std::core::string::vector_test @test;
import std::core::test, std::core::mem::vm;

<*
 Run the body with strings that start right after an inaccessible page, and strings that end right before one,
 so that any access outside of the string crashes.
*>
macro @guarded_strings(sz max_len; @body(String s))
{
	sz page = mem::os_pagesize();
	char* ptr = vm::alloc(page * 3, PROTECTED)!!;
	defer (void)vm::release(ptr, page * 3);
	vm::commit(ptr + page, page)!!;
	for (sz len = 0; len <= max_len; len++)
	{
		@body((String)(ptr + page)[:len]);
		@body((String)(ptr + page * 2 - len)[:len]);
	}
}

fn void char_search_at_all_positions()
{
	@guarded_strings(150; String s)
	{
		s[..] = 'a';
		test::eq(s.index_of_char('x') ?? -1, -1);
		test::eq(s.rindex_of_char('x') ?? -1, -1);
		test::eq(scalar::index_of_char_from(s, 'x', 0), -1);
		test::eq(scalar::rindex_of_char(s, 'x'), -1);
		for (sz pos = 0; pos < s.len; pos++)
		{
			s[pos] = 'x';
			s[^1] = 'x';
			test::eq(s.index_of_char('x')!!, pos);
			test::eq(scalar::index_of_char_from(s, 'x', 0), pos);
			s[^1] = 'a';
			s[pos] = 'x';
			s[0] = 'x';
			test::eq(s.rindex_of_char('x')!!, pos);
			test::eq(scalar::rindex_of_char(s, 'x'), pos);
			s[0] = 'a';
			s[pos] = 'a';
		}
	};
}

fn void char_search_from_all_starts()
{
	@guarded_strings(90; String s)
	{
		s[..] = 'a';
		for (sz pos = 0; pos < s.len; pos++)
		{
			s[pos] = 'x';
			for (sz start = 0; start < s.len; start++)
			{
				sz expected = start <= pos ? pos : -1;
				test::eq(s.index_of_char_from('x', start) ?? -1, expected);
				test::eq(scalar::index_of_char_from(s, 'x', start), expected);
			}
			s[pos] = 'a';
		}
		foreach (sz start : (sz[]){ s.len, s.len + 1, s.len + 100, sz::max - 15, sz::max })
		{
			test::eq(s.index_of_char_from('a', start) ?? -1, -1);
			test::eq(scalar::index_of_char_from(s, 'a', start), -1);
		}
	};
}

// The other bytes only differ in a single bit, or are one more or one less than the one we look for.
fn void char_search_all_byte_values()
{
	@guarded_strings(20; String s)
	{
		for (int i = 0; i < 256 && s.len; i++)
		{
			char c = (char)i;
			foreach (char other : (char[]){ c ^ 1, c ^ 0x80, (char)(i + 1), (char)(i - 1), (char)~i })
			{
				s[..] = other;
				test::eq(s.index_of_char(c) ?? -1, -1);
				test::eq(s.rindex_of_char(c) ?? -1, -1);
				test::eq(scalar::index_of_char_from(s, c, 0), -1);
				test::eq(scalar::rindex_of_char(s, c), -1);
				sz pos = i % s.len;
				s[pos] = c;
				test::eq(s.index_of_char(c)!!, pos);
				test::eq(s.rindex_of_char(c)!!, pos);
				test::eq(scalar::index_of_char_from(s, c, 0), pos);
				test::eq(scalar::rindex_of_char(s, c), pos);
			}
		}
	};
}

fn void substring_search_at_all_positions()
{
	foreach (String substr : (String[]){ "x", "xy", "xyz", "xaay", "xaaaaaaaaaaaaaaaay" })
	{
		sz needed = substr.len;
		@guarded_strings(110; String s)
		{
			// Partial matches at both ends.
			for (sz pos = 1 - needed; pos < s.len; pos++)
			{
				s[..] = 'a';
				for (sz i = 0; i < needed; i++)
				{
					if (pos + i >= 0 && pos + i < s.len) s[pos + i] = substr[i];
				}
				sz expected = pos >= 0 && pos + needed <= s.len ? pos : -1;
				test::eq(s.index_of(substr) ?? -1, expected);
				test::eq(s.rindex_of(substr) ?? -1, expected);
				test::eq(scalar::index_of(s, substr), expected);
				test::eq(scalar::rindex_of(s, substr), expected);
			}
		};
	}
}

// Few different bytes give both many matches and many near misses.
fn void search_random_strings()
{
	char[20] substr_buf;
	uint random = 1;
	for (int round = 0; round < 60; round++)
	{
		uint different = 2 + (uint)round % 2;
		char base = round % 3 ? 'a' : 0xff;
		@guarded_strings(150; String s)
		{
			String substr = (String)substr_buf[:1 + (s.len + round) % 20];
			foreach (&c : s) *c = base + (char)(scalar::next_random(&random) % different);
			foreach (&c : substr) *c = base + (char)(scalar::next_random(&random) % different);
			if (round % 4 == 0 && s.len >= substr.len)
			{
				substr[..] = s[(sz)(scalar::next_random(&random) % (uint)(s.len - substr.len + 1)) : substr.len];
			}
			sz first = -1;
			sz last = -1;
			for (sz i = 0; i <= s.len - substr.len; i++)
			{
				if (s[i : substr.len] != substr) continue;
				if (first < 0) first = i;
				last = i;
			}
			test::eq(s.index_of(substr) ?? -1, first);
			test::eq(s.rindex_of(substr) ?? -1, last);
			test::eq(scalar::index_of(s, substr), first);
			test::eq(scalar::rindex_of(s, substr), last);
		};
	}
}

fn void substring_search_empty()
{
	foreach (String s : (String[]){ "", "abc", "a string longer than 16 bytes" })
	{
		test::eq(s.index_of("")!!, 0);
		test::eq(s.rindex_of("")!!, s.len);
	}
	test::eq("".index_of("a") ?? -1, -1);
	test::eq("".rindex_of("a") ?? -1, -1);
}

fn void convert_case_all_byte_values()
{
	@guarded_strings(33; String s)
	{
		for (sz pos = 0; pos < s.len; pos++)
		{
			for (int i = 0; i < 256; i++)
			{
				char c = (char)i;
				char upper = c >= 'a' && c <= 'z' ? c - 32 : c;
				char lower = c >= 'A' && c <= 'Z' ? c + 32 : c;
				// The neighbours should not affect each other.
				for (int round = 0; round < 8; round++)
				{
					char other = round < 4 ? 0xff : 'm';
					int variant = round % 4;
					s[..] = other;
					s[pos] = c;
					switch (variant)
					{
						case 0: s.convert_to_upper();
						case 1: scalar::convert_to_upper(s);
						case 2: s.convert_to_lower();
						case 3: scalar::convert_to_lower(s);
					}
					char other_expected = variant < 2 && other == 'm' ? 'M' : other;
					char expected = variant < 2 ? upper : lower;
					bool ok = s[pos] == expected;
					foreach (j, x : s) if (j != pos && x != other_expected) ok = false;
					test::@check(ok, "variant %s, length %s, position %s, byte %s", variant, s.len, pos, i);
				}
			}
		}
	};
}

// Strings already in the right case must not be written to.
fn void convert_case_read_only()
{
	sz page = mem::os_pagesize();
	char* ptr = vm::alloc(page, PROTECTED)!!;
	defer (void)vm::release(ptr, page);
	vm::commit(ptr, page)!!;
	ptr[:32] = "already lower case, {}[]@`~ 0123"[..];
	ptr[64:32] = "ALREADY UPPER CASE, {}[]@`~ 0123"[..];
	vm::protect(ptr, page, READ)!!;
	for (sz len = 0; len <= 32; len++)
	{
		String lower = (String)ptr[:len];
		String upper = (String)(ptr + 64)[:len];
		lower.convert_to_lower();
		upper.convert_to_upper();
		scalar::convert_to_lower(lower);
		scalar::convert_to_upper(upper);
	}
}

module std::core::string::vector_test::scalar;
import std::core::string @public;

fn sz index_of_char_from(String s, char c, sz start) => string::string_index_of_char_from(s, c, start, $vectors: false) ?? -1;
fn sz rindex_of_char(String s, char c) => string::string_rindex_of_char(s, c, $vectors: false) ?? -1;
fn sz index_of(String s, String substr) => string::string_index_of(s, substr, $vectors: false) ?? -1;
fn sz rindex_of(String s, String substr) => string::string_rindex_of(s, substr, $vectors: false) ?? -1;
fn void convert_to_upper(String s) => string::string_flip_case(s, 'a', $vectors: false);
fn void convert_to_lower(String s) => string::string_flip_case(s, 'A', $vectors: false);

fn uint next_random(uint* state)
{
	*state = *state * 1103515245 + 12345;
	return *state >> 16;
}
