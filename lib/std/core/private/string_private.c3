module std::core::string @private;
import std::math;

macro char[<16>] index_of_load_chunk(char* ptr) @local => mem::load((char[<16>]*)ptr, 1);

// The index of the first match, or 16 if there is none.
macro sz index_of_first_match(bool[<16>] matches) @local
{
	ulong[<2>] mask = bitcast(math::select(matches, (char[<16>])0xff, (char[<16>])0), ulong[<2>]);
	if (mask[0]) return (sz)(env::BIG_ENDIAN ? mask[0].clz() : mask[0].ctz()) / 8;
	if (mask[1]) return (sz)(env::BIG_ENDIAN ? mask[1].clz() : mask[1].ctz()) / 8 + 8;
	return 16;
}

macro sz? string_index_of_char_from(self, char character, sz start_index)
{
	sz len = self.len;
	sz i = start_index;
	$if $$VECTOR_SIZE:
		char[<16>] wanted = character;
		switch
		{
			case i <= len - 16:
				bool[<16>] first = index_of_load_chunk(&self[i]).comp_eq(wanted);
				bool[<16>] last = index_of_load_chunk(&self[len - 16]).comp_eq(wanted);
				if (i >= len - 32 && !(first | last).or()) return NOT_FOUND~;
				sz match = index_of_first_match(first);
				if (match < 16) return i + match;
				i += 16;
				if (i >= len - 48 && i < len - 16)
				{
					bool[<16>] second = index_of_load_chunk(&self[i]).comp_eq(wanted);
					bool[<16>] third = index_of_load_chunk(&self[len - 32]).comp_eq(wanted);
					if (!(second | third | last).or()) return NOT_FOUND~;
				}
				for (; i <= len - 64; i += 64)
				{
					bool[<16>] a = index_of_load_chunk(&self[i]).comp_eq(wanted);
					bool[<16>] b = index_of_load_chunk(&self[i + 16]).comp_eq(wanted);
					bool[<16>] c = index_of_load_chunk(&self[i + 32]).comp_eq(wanted);
					bool[<16>] d = index_of_load_chunk(&self[i + 48]).comp_eq(wanted);
					if ((a | b | c | d).or()) break;
				}
				for (; i < len - 16; i += 16)
				{
					match = index_of_first_match(index_of_load_chunk(&self[i]).comp_eq(wanted));
					if (match < 16) return i + match;
				}
				match = index_of_first_match(last);
				if (match < 16) return len - 16 + match;
				return NOT_FOUND~;
			case i <= len - 8:
				ulong[<2>] ends = { mem::load((ulong*)&self[i], 1), mem::load((ulong*)&self[len - 8], 1) };
				bool[<16>] matches = bitcast(ends, char[<16>]).comp_eq(wanted);
				if (!matches.or()) return NOT_FOUND~;
				sz match = index_of_first_match(matches);
				return match < 8 ? i + match : len - 16 + match;
			case i <= len - 4:
				uint start = mem::load((uint*)&self[i], 1);
				uint end = mem::load((uint*)&self[len - 4], 1);
				bool[<16>] matches = bitcast((uint[<4>]){ start, end, start, end }, char[<16>]).comp_eq(wanted);
				if (!matches.or()) return NOT_FOUND~;
				sz match = index_of_first_match(matches);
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