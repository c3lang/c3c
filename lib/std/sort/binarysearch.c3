module std::sort;

<*
Perform a binary search over the sorted array and return the index
in [0..array.len] where x would be inserted or cmp(i) is true and cmp(j) is true for j in [i..array.len - 1).

 @require @list_is_by_ref(list) : "Expected a list passed by reference or a slice"
 @require @is_sortable(list) : "The list must be sortable"
 @require @is_valid_cmp_fn(#cmp: ...cmp, #list: list, #context: ...context) : "Expected a comparison function which compares values"
 @require @is_valid_context(#cmp: ...cmp, #context: ...context) : "Expected a valid context"
*>
macro sz binarysearch(list, element, cmp = ..., context = ...) @builtin
{
	var used_cmp = $defined(cmp) ??? cmp : (TypeNotSet)null;
	var used_ctx = $defined(context) ??? context : (TypeNotSet)null;
	return _binarysearch{$Typeof(list), $Typeof(element), $Typeof(used_cmp), $Typeof(used_ctx)}(list, element, used_cmp, used_ctx);
}

fn sz _binarysearch(ListType list, ElementType element, CmpFnType cmp, ContextType context) <ListType, ElementType, CmpFnType, ContextType> @noinline @local
{
	sz i;
	var $no_cmp = $Typeof(cmp) == TypeNotSet;
	var $has_context = $Typeof(context) != TypeNotSet;

	$if @kindof(list) == SLICE:
		sz len = lengthof(list);
		for (sz j = len; i < j;)
		{
			sz half = i + (j - i) / 2;
			$if $no_cmp:
				switch
				{
					case greater(list[half], element): j = half;
					case less(list[half], element): i = half + 1;
					default: return half;
				}
			$else

				$switch:
					$case $defined(cmp(list[0], list[0], context)):
						int res = cmp(list[half], element, context);
					$case $defined(cmp(list[0], list[0])):
						assert(!$has_context);
						int res = cmp(list[half], element);
					$case $defined(cmp(&list[0], &list[0], context)):
						int res = cmp(&list[half], &element, context);
					$case $defined(cmp(&list[0], &list[0])):
						assert(!$has_context);
						int res = cmp(&list[half], &element);
					$default:
						assert(false, "Invalid comparison function");
				$endswitch
				switch
				{
					case res > 0: j = half;
					case res < 0: i = half + 1;
					default: return half;
				}
			$endif
		}
	$else
		sz len = lengthof(*list);
		for (sz j = len; i < j;)
		{
			sz half = i + (j - i) / 2;
			$if $no_cmp:
				switch
				{
					case greater((*list)[half], element): j = half;
					case less((*list)[half], element): i = half + 1;
					default: return half;
				}
			$else
				$switch:
					$case $defined(cmp((*list)[0], (*list)[0], context)):
						int res = cmp((*list)[half], element, context);
					$case $defined(cmp((*list)[0], (*list)[0])):
						assert(!$has_context);
						int res = cmp((*list)[half], element);
					$case $defined(cmp(&(*list)[0], &(*list)[0], context)):
						int res = cmp(&(*list)[half], &element, context);
					$case $defined(cmp(&(*list)[0], &(*list)[0])):
						assert(!$has_context);
						int res = cmp(&(*list)[half], &element);
					$default:
						assert(false, "Invalid comparison function");
				$endswitch
				switch
				{
					case res > 0: j = half;
					case res < 0: i = half + 1;
					default: return half;
				}
			$endif
		}
	$endif
	return i;
}