module std::core::string @private;
import std::math;

// The index of the first match, or 16 if there is none.
macro sz index_of_first_match_16(bool[<16>] matches) @local
{
	ulong[<2>] mask = bitcast(math::select(matches, (char[<16>])0xff, (char[<16>])0), ulong[<2>]);
	if (mask[0]) return (sz)(env::BIG_ENDIAN ??? mask[0].clz() : mask[0].ctz()) / 8;
	if (mask[1]) return (sz)(env::BIG_ENDIAN ??? mask[1].clz() : mask[1].ctz()) / 8 + 8;
	return 16;
}

// The index of the first match, or 8 if there is none.
macro sz index_of_first_match_8(bool[<8>] matches) @local
{
	ulong mask = bitcast(math::select(matches, (char[<8>])0xff, (char[<8>])0), ulong);
	if (!mask) return 8;
	return (sz)(env::BIG_ENDIAN ??? mask.clz() : mask.ctz()) / 8;
}

// The index of the last match, or -1 if there is none.
macro sz index_of_last_match_16(bool[<16>] matches) @local
{
	ulong[<2>] mask = bitcast(math::select(matches, (char[<16>])0xff, (char[<16>])0), ulong[<2>]);
	if (mask[1]) return 15 - (sz)(env::BIG_ENDIAN ??? mask[1].ctz() : mask[1].clz()) / 8;
	if (mask[0]) return 7 - (sz)(env::BIG_ENDIAN ??? mask[0].ctz() : mask[0].clz()) / 8;
	return -1;
}

// The index of the last match, or -1 if there is none.
macro sz index_of_last_match_8(bool[<8>] matches) @local
{
	ulong mask = bitcast(math::select(matches, (char[<8>])0xff, (char[<8>])0), ulong);
	if (!mask) return -1;
	return 7 - (sz)(env::BIG_ENDIAN ??? mask.ctz() : mask.clz()) / 8;
}

macro bool[<16>] check_eq_at_16(char* ptr, sz i, char[<16>] match) @local
{
	return (*(char[<16>]*)&ptr[i]).comp_eq(match);
}

macro sz? string_index_of_char_from(self, char character, sz start_index, bool $vectors = $$VECTOR_SIZE > 0)
{
	sz len = self.len;
	sz i = start_index;
	char* ptr = self.ptr;
	$if $vectors:
		char[<16>] wanted = character;
		switch
		{
			case i <= len - 16:
				bool[<16>] first = check_eq_at_16(ptr, i, wanted);
				bool[<16>] last = check_eq_at_16(ptr, len - 16, wanted);
				if (i >= len - 32 && !(first | last).or()) return NOT_FOUND~;
				sz match = index_of_first_match_16(first);
				if (match < 16) return i + match;
				i += 16;
				if (i >= len - 48 && i < len - 16)
				{
					bool[<16>] second = check_eq_at_16(ptr, i, wanted);
					bool[<16>] third = check_eq_at_16(ptr, len - 32, wanted);
					if (!(second | third | last).or()) return NOT_FOUND~;
				}
				for (; i <= len - 64; i += 64)
				{
					bool[<16>] a = check_eq_at_16(ptr, i, wanted);
					bool[<16>] b = check_eq_at_16(ptr, i + 16, wanted);
					bool[<16>] c = check_eq_at_16(ptr, i + 32, wanted);
					bool[<16>] d = check_eq_at_16(ptr, i + 48, wanted);
					if ((a | b | c | d).or()) break;
				}
				for (; i < len - 16; i += 16)
				{
					match = index_of_first_match_16(check_eq_at_16(ptr, i, wanted));
					if (match < 16) return i + match;
				}
				match = index_of_first_match_16(last);
				if (match < 16) return len - 16 + match;
				return NOT_FOUND~;
			case i <= len - 8:
				char[<8>] wanted_half = character;
				sz match = index_of_first_match_8((*(char[<8>]*)&self[i]).comp_eq(wanted_half));
				if (match < 8) return i + match;
				match = index_of_first_match_8((*(char[<8>]*)&self[len - 8]).comp_eq(wanted_half));
				if (match < 8) return len - 8 + match;
				return NOT_FOUND~;
			case i <= len - 4:
				uint start = mem::load((uint*)&self[i], 1);
				uint end = mem::load((uint*)&self[len - 4], 1);
				bool[<16>] matches = bitcast((uint[<4>]){ start, end, start, end }, char[<16>]).comp_eq(wanted);
				if (!matches.or()) return NOT_FOUND~;
				sz match = index_of_first_match_16(matches);
				return match < 4 ? i + match : len - 8 + match;
			default:
				if (i >= len) return NOT_FOUND~;
				sz middle = i + (len - i) / 2;
				if (self[i] == character) return i;
				if (self[middle] == character) return middle;
				if (self[len - 1] == character) return len - 1;
				return NOT_FOUND~;
		}
	$else
		var $Word = env::ARCH_TYPE == WASM32 ??? ulong : usz;
		if (i <= len - 2 * $Word::size)
		{
			for (; (uptr)&self[i] % $Word::size; i++)
			{
				if (self[i] == character) return i;
			}
			$Word ones = $Word::max / 255;
			$Word wanted = ones * character;
			for (; i <= len - $Word::size; i += $Word::size)
			{
				$Word diff = *($Word*)&self[i] ^ wanted;
				if ((diff - ones) & ~diff & (ones << 7)) break;
			}
		}
		for (; i < len; i++)
		{
			if (self[i] == character) return i;
		}
		return NOT_FOUND~;
	$endif
}

macro sz? string_rindex_of_char(self, char character, bool $vectors = $$VECTOR_SIZE > 0)
{
	sz len = self.len;
	char* ptr = self.ptr;
	$if $vectors:
		switch
		{
			case len >= 16:
				char[<16>] wanted = character;
				sz i = len - 16;
				bool[<16>] first = check_eq_at_16(ptr, 0, wanted);
				bool[<16>] last = check_eq_at_16(ptr, i, wanted);
				if (i <= 16 && !(first | last).or()) return NOT_FOUND~;
				sz match = index_of_last_match_16(last);
				if (match >= 0) return i + match;
				if (i > 16 && i <= 48)
				{
					bool[<16>] second = check_eq_at_16(ptr, 16, wanted);
					bool[<16>] third = check_eq_at_16(ptr, i - 16, wanted);
					if (!(first | second | third).or()) return NOT_FOUND~;
				}
				for (; i >= 64; i -= 64)
				{
					bool[<16>] a = check_eq_at_16(ptr, i - 16, wanted);
					bool[<16>] b = check_eq_at_16(ptr, i - 32, wanted);
					bool[<16>] c = check_eq_at_16(ptr, i - 48, wanted);
					bool[<16>] d = check_eq_at_16(ptr, i - 64, wanted);
					if ((a | b | c | d).or()) break;
				}
				for (; i > 16; i -= 16)
				{
					match = index_of_last_match_16(check_eq_at_16(ptr, i - 16, wanted));
					if (match >= 0) return i - 16 + match;
				}
				match = index_of_last_match_16(first);
				if (match >= 0) return match;
				return NOT_FOUND~;
			case len >= 8:
				char[<8>] wanted = character;
				sz match = index_of_last_match_8((*(char[<8>]*)&self[len - 8]).comp_eq(wanted));
				if (match >= 0) return len - 8 + match;
				match = index_of_last_match_8((*(char[<8>]*)&self[0]).comp_eq(wanted));
				if (match >= 0) return match;
				return NOT_FOUND~;
			case len >= 4:
				uint start = mem::load((uint*)&self[0], 1);
				uint end = mem::load((uint*)&self[len - 4], 1);
				bool[<16>] matches = bitcast((uint[<4>]){ start, end, start, end }, char[<16>]).comp_eq((char[<16>])character);
				if (!matches.or()) return NOT_FOUND~;
				sz match = index_of_last_match_16(matches);
				return match < 12 ? match - 8 : len - 16 + match;
			default:
				if (len == 0) return NOT_FOUND~;
				if (self[len - 1] == character) return len - 1;
				if (self[len / 2] == character) return len / 2;
				if (self[0] == character) return 0;
				return NOT_FOUND~;
		}
	$else
		var $Word = env::ARCH_TYPE == WASM32 ??? ulong : usz;
		sz i = len;
		if (i >= 2 * $Word::size)
		{
			for (; (uptr)(self.ptr + i) % $Word::size; i--)
			{
				if (self[i - 1] == character) return i - 1;
			}
			$Word ones = $Word::max / 255;
			$Word wanted = ones * character;
			for (; i >= $Word::size; i -= $Word::size)
			{
				$Word diff = *($Word*)&self[i - $Word::size] ^ wanted;
				if ((diff - ones) & ~diff & (ones << 7)) break;
			}
		}
		while (i > 0)
		{
			if (self[--i] == character) return i;
		}
		return NOT_FOUND~;
	$endif
}

// Four bits per match, the first position in the lowest bits.
macro ulong index_of_match_mask(bool[<16>] matches) @local
{
	ushort[<8>] pairs = bitcast(math::select(matches, (char[<16>])0xff, (char[<16>])0), ushort[<8>]);
	ulong mask = bitcast((char[<8>])(pairs >> 4), ulong);
	return env::BIG_ENDIAN ??? $$bitreverse(mask) : mask;
}

// Eight bits per match, the first position in the lowest bits.
macro ulong index_of_match_mask_half(bool[<8>] matches) @local
{
	ulong mask = bitcast(math::select(matches, (char[<8>])0xff, (char[<8>])0), ulong);
	return env::BIG_ENDIAN ??? $$bitreverse(mask) : mask;
}

// Match the first, middle and last byte of the substring at the positions starting from ptr.
macro index_of_candidates(char* ptr, sz needed, first, middle, last) @local
{
	var $Chunk = $Typeof(first);
	// ---- NOTE THIS CODE: a single expression is miscompiled by LLVM for wasm with simd128 at -O0
	var first_found = (*($Chunk*)ptr).comp_eq(first);
	var middle_found = (*($Chunk*)(ptr + needed / 2)).comp_eq(middle);
	var last_found = (*($Chunk*)(ptr + needed - 1)).comp_eq(last);
	return first_found & middle_found & last_found;
}

macro bool index_of_any_candidate_64(char* ptr, sz needed, char[<16>] first, char[<16>] middle, char[<16>] last) @local
{
	return (index_of_candidates(ptr, needed, first, middle, last)
		| index_of_candidates(ptr + 16, needed, first, middle, last)
		| index_of_candidates(ptr + 32, needed, first, middle, last)
		| index_of_candidates(ptr + 48, needed, first, middle, last)).or();
}

macro sz? string_index_of(self, String substr, bool $vectors = $$VECTOR_SIZE > 0)
{
	sz needed = substr.len;
	sz end = self.len - needed + 1;
	sz i;
	$if $vectors:
		if (end >= 16)
		{
			char[<16>] first = substr[0];
			char[<16>] middle = substr[needed / 2];
			char[<16>] last = substr[^1];
			for (; i < end; i += 16)
			{
				for (; i <= end - 64; i += 64)
				{
					if (index_of_any_candidate_64(&self[i], needed, first, middle, last)) break;
				}
				if (i == end) break;
				if (i > end - 16) i = end - 16;
				ulong mask = index_of_match_mask(index_of_candidates(&self[i], needed, first, middle, last));
				while (mask)
				{
					int bit = (int)mask.ctz();
					sz index = i + bit / 4;
					if (self[index : needed] == substr) return index;
					mask ^= 0xful << bit;
				}
			}
			return NOT_FOUND~;
		}
		if (end >= 8)
		{
			char[<8>] first = substr[0];
			char[<8>] middle = substr[needed / 2];
			char[<8>] last = substr[^1];
			while (true)
			{
				ulong mask = index_of_match_mask_half(index_of_candidates(&self[i], needed, first, middle, last));
				while (mask)
				{
					int bit = (int)mask.ctz();
					sz index = i + bit / 8;
					if (self[index : needed] == substr) return index;
					mask ^= 0xfful << bit;
				}
				if (i == end - 8) return NOT_FOUND~;
				i = end - 8;
			}
		}
	$endif
	char first_char = substr[0];
	for (; i < end; i++)
	{
		if (self[i] == first_char && self[i : needed] == substr) return i;
	}
	return NOT_FOUND~;
}

macro sz? string_rindex_of(self, String substr, bool $vectors = $$VECTOR_SIZE > 0)
{
	sz needed = substr.len;
	sz i = self.len - needed + 1;
	$if $vectors:
		if (i >= 16)
		{
			char[<16>] first = substr[0];
			char[<16>] middle = substr[needed / 2];
			char[<16>] last = substr[^1];
			for (; i > 0; i -= 16)
			{
				for (; i >= 64; i -= 64)
				{
					if (index_of_any_candidate_64(&self[i - 64], needed, first, middle, last)) break;
				}
				if (i == 0) break;
				if (i < 16) i = 16;
				ulong mask = index_of_match_mask(index_of_candidates(&self[i - 16], needed, first, middle, last));
				while (mask)
				{
					int bit = 60 - (int)mask.clz();
					sz index = i - 16 + bit / 4;
					if (self[index : needed] == substr) return index;
					mask ^= 0xful << bit;
				}
			}
			return NOT_FOUND~;
		}
		if (i >= 8)
		{
			char[<8>] first = substr[0];
			char[<8>] middle = substr[needed / 2];
			char[<8>] last = substr[^1];
			while (true)
			{
				ulong mask = index_of_match_mask_half(index_of_candidates(&self[i - 8], needed, first, middle, last));
				while (mask)
				{
					int bit = 56 - (int)mask.clz();
					sz index = i - 8 + bit / 8;
					if (self[index : needed] == substr) return index;
					mask ^= 0xfful << bit;
				}
				if (i == 8) return NOT_FOUND~;
				i = 8;
			}
		}
	$endif
	char first_char = substr[0];
	while (i > 0)
	{
		if (self[--i] == first_char && self[i : needed] == substr) return i;
	}
	return NOT_FOUND~;
}

// Flip the case of the letters in the chunk, a letter is one of the 26 characters starting with $first_letter.
macro string_flip_case_chunk(char* ptr, $Chunk, char $first_letter) @local
{
	$Chunk ones = $Chunk::max / 255;
	$Chunk chunk = mem::load(($Chunk*)ptr, 1);
	$Chunk low_bits = chunk & (ones * 0x7f);
	$Chunk from_first = low_bits + ones * (0x80 - $first_letter);
	$Chunk after_last = low_bits + ones * (0x80 - 26 - $first_letter);
	$Chunk letters = from_first & ~after_last & ~chunk & (ones << 7);
	if (letters) mem::store(($Chunk*)ptr, chunk ^ (letters >> 2), 1);
}

// Unchanged strings are never written to, as they may be read only.
macro string_flip_case(self, char $first_letter, bool $vectors = $$VECTOR_SIZE > 0)
{
	sz len = self.len;
	sz i;
	$if $vectors:
		for (; i <= len - 16; i += 16)
		{
			char[<16>] chunk = *(char[<16>]*)&self[i];
			bool[<16>] letters = (chunk - (char[<16>])$first_letter).comp_lt((char[<16>])26);
			if (letters.or()) *(char[<16>]*)&self[i] = math::select(letters, chunk ^ (char[<16>])0x20, chunk);
		}
		if (i <= len - 8)
		{
			string_flip_case_chunk(&self[i], ulong, $first_letter);
			i += 8;
		}
	$else
		for (; i <= len - 8; i += 8) string_flip_case_chunk(&self[i], ulong, $first_letter);
	$endif
	if (i <= len - 4)
	{
		string_flip_case_chunk(&self[i], uint, $first_letter);
		i += 4;
	}
	for (; i < len; i++)
	{
		if ((char)(self[i] - $first_letter) < 26) self[i] ^= 0x20;
	}
}

<*
 Load the first 1 - 8 digits of a longer or equally long string, padded with '0' on the left to eight digits.

 @require count > 0 && count <= 8 && count <= len
*>
macro ulong load_padded_digits(char* ptr, sz count, sz len) @private
{
	ulong value;
	int padding = (int)(8 - count) * 8;
	switch
	{
		case len >= 8:
			value = load_eight(ptr) << padding;
		case len >= 4:
			uint first = mem::load((uint*)ptr, 1);
			uint last = mem::load((uint*)(ptr + len - 4), 1);
			$if env::BIG_ENDIAN:
				first = bswap(first);
				last = bswap(last);
			$endif
			value = (ulong)first << padding | (ulong)last << 32;
		default:
			value = (ulong)ptr[0] << padding | (ulong)ptr[len / 2] << (padding + (int)(len / 2) * 8) | (ulong)ptr[len - 1] << 56;
	}
	return value | 0x30303030303030 >> (56 - padding);
}

<*
 Convert plain decimal digits, eight at a time.

 @return? MALFORMED_INTEGER : "If there is anything but digits, or the value does not fit"
*>
macro decimal_to_integer(char[] digits, bool is_negative, $Type) @private
{
	var $Unsigned = $Type::size > 8 ??? uint128 : ulong;
	sz len = digits.len;
	if (!len) return MALFORMED_INTEGER~;
	sz head = (len - 1) % 8 + 1;
	ulong chunk = load_padded_digits(digits.ptr, head, len);
	if (!is_eight_digits(chunk)) return MALFORMED_INTEGER~;
	$Unsigned value = eight_digits(chunk);
	for (sz i = head; i < len; i += 8)
	{
		chunk = load_eight(digits.ptr + i);
		if (!is_eight_digits(chunk)) return MALFORMED_INTEGER~;
		value = value.overflow_mul(100000000).overflow_add(eight_digits(chunk)) ?? MALFORMED_INTEGER~!;
	}
	if (value > ($Unsigned)$Type::max + ($Unsigned)is_negative) return MALFORMED_INTEGER~;
	return ($Type)(is_negative ? -value : value);
}
