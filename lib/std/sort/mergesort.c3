module std::sort;

<*
 Sort list using the mergesort algorithm.

 @require @list_is_by_ref(list) : "Expected a list passed by reference, or slice passed by value"
 @require @is_sortable(list) : "The list must be indexable and support .len or .len()"
 @require @is_valid_cmp_fn(#cmp: ...cmp, #list: list, #context: ...context) : "Expected a comparison function which compares values"
 @require @is_valid_context(#cmp: ...cmp, #context: ...context) : "Expected a valid context"

 @param list : "The list to sort"
 @param cmp : "The comparison function"
 @param context : "The context to use with the comparison function as needed"
 @param buffer_allocator : "The allocator to use for allocating a buffer used by merge. Defaults to tmem."
*>
macro void mergesort(list, cmp = ..., context = ..., buffer_allocator = tmem) @builtin
{
	var used_cmp = $defined(cmp) ??? cmp : (TypeNotSet)null;
	var used_ctx = $defined(context) ??? context : (TypeNotSet)null;
	$if @kindof(list) == SLICE:
		msort{$Typeof(list), $Typeof(used_cmp), $Typeof(used_ctx)}(list, used_cmp, used_ctx, buffer_allocator);
	$else
		msort{$Typeof(*list), $Typeof(used_cmp), $Typeof(used_ctx)}(list, used_cmp, used_ctx, buffer_allocator);
	$endif
}

module std::sort <Type, CmpFn, Context> @private;

fn void msort(ListType list, CmpFn cmp, Context context, Allocator allocator)
{
	sz len = list_len(list);
	if (len <= 1) return;
	ElementType[] buff = alloc::alloc_array_aligned(allocator, ElementType, len / 2);
	msort_split(list, buff, 0, len, cmp, context);
	alloc::free_aligned(allocator, buff);
}

<*
@require left <= right : "Indexing has to be done from lower to higher index"
*>
fn void msort_split(ListType list, ElementType[] buff, sz left, sz right, CmpFn cmp, Context context)
{
	if (right - left <= 16)
	{
		isort(list, left, right, cmp, context);
		return;
	}
	sz mid = left + (right - left) / 2;
	msort_split(list, buff, left, mid, cmp, context);
	msort_split(list, buff, mid, right, cmp, context);
	merge(list, buff, left, mid, right, cmp, context);
}

<*
@require left <= mid : "Indexing has to be done from lower to higher index"
@require mid <= right : "Indexing has to be done from lower to higher index"
*>
fn void merge(ListType list, ElementType[] buff, sz left, sz mid, sz right, CmpFn cmp, Context context)
{
	var $has_cmp = $Typeof(cmp) != TypeNotSet;
	var $has_context = $Typeof(context) != TypeNotSet;
	var $cmp_by_value = $has_cmp &&& $defined($Typefrom(CmpFn::params[0].type) v = list_get(list, 0));

	sz n = mid - left;
	for (sz i = 0; i < n; i++) buff[i] = list_get(list, left + i);
	sz i = 0;
	sz j = mid;
	sz k = left;
	while (i < n && j < right)
	{
		$switch:
			$case $cmp_by_value && $has_context:
				bool cmp_result = cmp(buff[i], list_get(list, j), context) <= 0;
			$case $cmp_by_value:
				bool cmp_result = cmp(buff[i], list_get(list, j)) <= 0;
			$case $has_cmp && $has_context:
				bool cmp_result = cmp(&buff[i], list_get_ref(list, j), context) <= 0;
			$case $has_cmp:
				bool cmp_result = cmp(&buff[i], list_get_ref(list, j)) <= 0;
			$default:
				bool cmp_result = less_eq(buff[i], list_get(list, j));
		$endswitch
		list_set(list, k++, cmp_result ? buff[i++] : list_get(list, j++));
	}
	while (i < n) list_set(list, k++, buff[i++]);
}
