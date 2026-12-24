module std::sort;

<*
 Sort list using the counting sort algorithm.

 @require @list_is_by_ref(list) : "Expected the list to be passed by reference"
 @require @is_sortable(list) : "The list must be indexable and support .len or .len()"
 @require @is_cmp_key_fn(#key_fn: ...key_fn, #list: list) : "Expected a transformation function which returns an unsigned integer."
*>
macro void countingsort(list, key_fn = ...) @builtin
{
	var list_length = @kindof(list) == SLICE ??? list.len : lengthof(*list);
	var $ListType = @kindof(list) == SLICE ??? $Typeof(list) : $Typeof(*list);
	$if $defined(key_fn):
		csort{$ListType, $Typeof(key_fn)}(list, 0, list_length, key_fn, (sz)0x7FFFFFFF);
	$else
		csort{$ListType, void*}(list, 0, list_length, (sz)0x7FFFFFFF);
	$endif
}

<*
 @require @is_valid_cmp_fn(#cmp: ...cmp, #list: list, #context: ...context) : "Expected a comparison function which compares values"
 @require @is_valid_context(#cmp: ...cmp, #context: ...context) : "Expected a valid context"
*>
macro void insertionsort_indexed(list, start, end, cmp = ..., context = ...) @builtin
{
	var used_cmp = $defined(cmp) ??? cmp : (TypeNotSet)null;
	var used_ctx = $defined(context) ??? context : (TypeNotSet)null;
	$if @kindof(list) == SLICE:
		isort{$Typeof((list)), $Typeof(used_cmp), $Typeof(used_ctx)}(list, (sz)start, (sz)end, used_cmp, used_ctx);
	$else
		isort{$Typeof((*list)), $Typeof(used_cmp), $Typeof(used_ctx)}(list, (sz)start, (sz)end, used_cmp, used_ctx);
	$endif

}

<*
 @require @is_valid_cmp_fn(#cmp: ...cmp, #list: list, #context: ...context) : "Expected a comparison function which compares values"
 @require @is_valid_context(#cmp: ...cmp, #context: ...context) : "Expected a valid context"
*>
macro void quicksort_indexed(list, start, end, cmp = ..., context = ...) @builtin
{
	var used_cmp = $defined(cmp) ??? cmp : (TypeNotSet)null;
	var used_ctx = $defined(context) ??? context : (TypeNotSet)null;
	$if @kindof(list) == SLICE:
		qsort{$Typeof((list)), $Typeof(used_cmp), $Typeof(used_ctx)}(list, (sz)start, (sz)(end - 1), used_cmp, used_ctx);
	$else
		qsort{$Typeof((*list)), $Typeof(used_cmp), $Typeof(used_ctx)}(list, (sz)start, (sz)(end - 1), used_cmp, used_ctx);
	$endif
}

module std::sort <Type, KeyFn> @local;

alias Counts @private = sz[256];
alias Ranges @private = sz[257];
alias Indexs @private = char[256];
alias ElementType = $Typeof((Type){}[0]);

const bool NO_KEY_FN @private = KeyFn::kind != FUNC;
const bool KEY_BY_VALUE @private = NO_KEY_FN ||| $defined($Typefrom(KeyFn::params[0].type) x = (ElementType){});
const bool LIST_HAS_REF @private = $defined(&(Type){}[0]);

alias KeyFnReturnType @if(!NO_KEY_FN) = KeyFn::returns ;
alias KeyFnReturnType @if(NO_KEY_FN) = ElementType;
alias CmpCallback @if(KEY_BY_VALUE && NO_KEY_FN) = fn int(ElementType, ElementType) ;
alias CmpCallback @if(!KEY_BY_VALUE && NO_KEY_FN) = fn int(ElementType*, ElementType*);
alias CmpCallback @if((KEY_BY_VALUE || !LIST_HAS_REF) && !NO_KEY_FN) = fn int(ElementType, ElementType, KeyFn);
alias CmpCallback @if(!KEY_BY_VALUE && LIST_HAS_REF && !NO_KEY_FN) = fn int(ElementType*, ElementType*, KeyFn);

const bool IS_SLICE = Type::kind == SLICE;
alias ListType = IS_SLICE ??? Type : Type*;
macro list_get(ListType l, i) @if(!IS_SLICE) => (*l)[i];
macro list_get(ListType l, i) @if(IS_SLICE) => l[i];
macro list_get_ref(ListType l, i) @if(!IS_SLICE) => &(*l)[i];
macro list_get_ref(ListType l, i) @if(IS_SLICE) => &l[i];

fn void csort(ListType list, sz low, sz high, KeyFn key_fn, sz byte_idx) @if (!NO_KEY_FN) @private
{
	_csort(list, low, high, byte_idx, key_fn);
}

fn void csort(ListType list, sz low, sz high, sz byte_idx) @if (NO_KEY_FN) @private
{
	_csort(list, low, high, byte_idx);
}

<*
 COMPATIBILITY: With the deprecation of `EMPTY_MACRO_SLOT` in 0.7.9, this inner function was introduced
 to prevent needing to further deprecate this module's downstream API. Since `key_fn` in `csort` appears
 inline with other position-based parameters, it would be a hassle to require all callers of `csort` to
 use named parameters when supplying `key_fn`.

 In other words, `csort(a_list, low, high, key_fn: some_fn, byte_idx: index_val)` breaks the existing API
 since explicitly naming `byte_idx` becomes a requirement.
*>
macro void _csort(ListType list, sz low, sz high, sz byte_idx, KeyFn key_fn = ...)
{
	if (high <= low) return;
	$switch:
		$case NO_KEY_FN:
			CmpCallback compare_fn = fn (lhs, rhs) => compare_to(lhs, rhs);
		$case !KEY_BY_VALUE && !LIST_HAS_REF:
			CmpCallback compare_fn = fn (lhs, rhs, key_fn) => compare_to(key_fn(&lhs), key_fn(&rhs));
		$default:
			CmpCallback compare_fn = fn (lhs, rhs, key_fn) => compare_to(key_fn(lhs), key_fn(rhs));
	$endswitch

	byte_idx = byte_idx >= KeyFnReturnType::size ? KeyFnReturnType::size - 1 : byte_idx;

	Counts counts;
	Ranges ranges;
	Indexs indexs;

	KeyFnReturnType mn = KeyFnReturnType::max;
	KeyFnReturnType mx = KeyFnReturnType::min;

	char last_key = 0;
	char keys_ordered = 1;

	for (sz i = low; i < high; i++)
	{
		$switch:
			$case NO_KEY_FN:
				KeyFnReturnType k = list_get(list, i) ^ KeyFnReturnType::min;
			$case KEY_BY_VALUE:
				KeyFnReturnType k = key_fn(list_get(list, i));
			$case LIST_HAS_REF:
				KeyFnReturnType k = key_fn(list_get_ref(list, i));
			$default:
				KeyFnReturnType k = key_fn(&&list_get(list, i));
		$endswitch;

		char key_byte = (char)((k >> (byte_idx * 8)) & 0xff);
		++counts[key_byte];

		mn = k < mn ? k : mn;
		mx = k > mx ? k : mx;

		keys_ordered = keys_ordered & (char)(key_byte >= last_key);
		last_key = key_byte;
	}

	KeyFnReturnType diff = mx - mn;
	if (diff == 0) return;

	ushort fallback0_count = 0;
	ushort fallback1_count = 0;
	ushort recursion_count = 0;

	sz total = 0;
	foreach (char i, count : counts)
	{
		indexs[fallback0_count]       = i;
		indexs[255 - recursion_count] = i;

		fallback0_count += (ushort)(count > 1 && count <= 32);
		recursion_count += (ushort)(count > 128);

		counts[i] = total;
		ranges[i] = total;
		total += count;
	}
	ranges[256] = total;

	ushort remaining_indexs = 256u - (fallback0_count + recursion_count);
	for (ushort i = 0; (i < 256) && remaining_indexs; i++)
	{
		indexs[fallback0_count + fallback1_count] = (char)i;
		sz count = ranges[i + 1] - ranges[i];
		ushort within_fallback1_range = (ushort)(count > 32 && count <= 128);
		fallback1_count += within_fallback1_range;
		remaining_indexs -= within_fallback1_range;
	}

	if (!keys_ordered)
	{
		sz sorted_count = 0;

		do
		{
			foreach (x, s : counts)
			{
				sz e = ranges[x + 1];
				sorted_count += (e - s);
				for (; s < e; s++)
				{
					$switch:
					$case NO_KEY_FN:
						KeyFnReturnType k = list_get(list, low + s) ^ KeyFnReturnType::min;
					$case KEY_BY_VALUE:
						KeyFnReturnType k = key_fn(list_get(list, low + s));
					$case LIST_HAS_REF:
						KeyFnReturnType k = key_fn(list_get_ref(list, low + s));
					$default:
						KeyFnReturnType k = key_fn(&&list_get(list, low + s));
					$endswitch;
					char k_idx = (char)(k >> (byte_idx * 8));
					sz target_idx = counts[k_idx];
					$if IS_SLICE:
						@swap(list[low + s], list[low + target_idx]);
					$else
						@swap((*list)[low + s], (*list)[low + target_idx]);
					$endif
					counts[k_idx]++;
				}
			}
		} while (sorted_count < ranges[256]);
	}

	if (byte_idx)
	{
		for (sz p = 0; p < fallback0_count; p++) {
			sz i = indexs[p];

			sz	start_offset = ranges[i];
			sz	end_offset   = ranges[i + 1];

			insertionsort_indexed(list, low + start_offset, low + end_offset, compare_fn, ...key_fn);
		}

		for (sz p = 0; p < fallback1_count; p++) {
			sz i = indexs[fallback0_count + p];

			sz	start_offset = ranges[i];
			sz	end_offset   = ranges[i + 1];

			quicksort_indexed(list, low + start_offset, low + end_offset, compare_fn, ...key_fn);
		}

		for (sz p = 0; p < recursion_count; p++)
		{
			sz i = indexs[255 - p];

			sz	start_offset = ranges[i];
			sz	end_offset   = ranges[i + 1];

			$if $defined(key_fn):
				csort(list, low + start_offset, low + end_offset, key_fn, byte_idx - 1);
			$else
				csort(list, low + start_offset, low + end_offset, byte_idx - 1);
			$endif
		}
	}
}
