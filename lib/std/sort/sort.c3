module std::sort;

<* Essentially `EmptySlot` but specifically for sorting macro expansions. *>
typedef TypeNotSet @private = void*;

macro bool @list_is_by_ref(#list) @const
{
	return @kindof(#list) == SLICE ||| (@kindof(#list) == POINTER &&& @kindof(*#list) != SLICE);
}

<*
 @require @list_is_by_ref(#list) : "Expected the list to be passed by ref or be a slice"
*>
macro bool @is_sortable(#list) @const
{
	$switch:
		$case @kindof(#list) == SLICE:
			return true;
		$case !$defined(*#list):
			return false;
		$case !$defined((*#list)[0]):
			return false;
		$case !$defined(lengthof(*#list)):
			return false;
		$case $defined(&(*#list)[0]) &&& $Typeof(&(*#list)[0]) != $Typeof((*#list)[0])*:
			return false;
		$default:
			return true;
	$endswitch
}

macro bool @is_any_sortable(#list) @const
{
	$switch @kindof(#list):
		$case SLICE:
			return true;
		$case POINTER:
			return @is_sortable(#list);
		$default:
			return $defined(#list[0]) &&& $defined(lengthof(#list))
				&&& !($defined(&#list[0]) &&& $Typeof(&#list[0]) != $Typeof(#list[0])*);
	$endswitch
}

macro bool @is_valid_context(#cmp = ..., #context = ...)
{
	return $defined(#cmp) || !$defined(#context);
}


<*
 @require @list_is_by_ref(#list) : "Expected the list to be passed by ref or be a slice"
*>
macro bool @is_valid_cmp_fn(#cmp = ..., #list = ..., #context = ...) @const
{
	$if !$defined(#cmp):
		return true;
	$else
		var $Type = $Typeof(#cmp);
		var $no_context = !$defined(#context);
		$switch:
			$case $Type::kind != FUNC ||| $Type::returns.kind != SIGNED_INT: return false;
			$case $no_context && $Type::params.len != 2: return false;
			$default:
				$if @kindof(#list) == SLICE:
					$switch:
						$case !$no_context &&& $defined(#cmp((#list)[0], (#list)[0], #context)): return true;
						$case $defined(#cmp((#list)[0], (#list)[0])): return $no_context;
						$case !$no_context &&& $defined(#cmp(&(#list)[0], &(#list)[0], #context)): return true;
						$case $defined(#cmp(&(#list)[0], &(#list)[0])): return  $no_context;
						$default: return false;
					$endswitch
				$else
					$switch:
						$case !$no_context &&& $defined(#cmp((*#list)[0], (*#list)[0], #context)): return true;
						$case $defined(#cmp((*#list)[0], (*#list)[0])): return $no_context;
						$case !$defined(&(*#list)[0]): return false;
						$case !$no_context &&& $defined(#cmp(&(*#list)[0], &(*#list)[0], #context)): return true;
						$case $defined(#cmp(&(*#list)[0], &(*#list)[0])): return  $no_context;
						$default: return false;
					$endswitch
				$endif
		$endswitch
	$endif
}

macro bool @is_any_valid_cmp_fn(#cmp = ..., #list = ..., #context = ...) @const
{
	$if !$defined(#cmp):
		return true;
	$else
		var $Type = $Typeof(#cmp);
		var $no_context = !$defined(#context);
		$switch:
			$case $Type::kind != FUNC ||| $Type::returns.kind != SIGNED_INT: return false;
			$default:
				$if @kindof(#list) != POINTER:
					$switch:
						$case !$no_context &&& $defined(#cmp((#list)[0], (#list)[0], #context)): return true;
						$case $defined(#cmp((#list)[0], (#list)[0])): return $no_context;
						$case !$no_context &&& $defined(#cmp(&&(#list)[0], &&(#list)[0], #context)): return true;
						$case $defined(#cmp(&&(#list)[0], &&(#list)[0])): return  $no_context;
						$default: return false;
					$endswitch
				$else
					$switch:
						$case !$no_context &&& $defined(#cmp((*#list)[0], (*#list)[0], #context)): return true;
						$case $defined(#cmp((*#list)[0], (*#list)[0])): return $no_context;
						$case !$no_context &&& $defined(#cmp(&&(*#list)[0], &&(*#list)[0], #context)): return true;
						$case $defined(#cmp(&&(*#list)[0], &&(*#list)[0])): return  $no_context;
						$default: return false;
					$endswitch
				$endif
		$endswitch
	$endif
}

<*
 @require @list_is_by_ref(#list) : "Expected the list to be passed by ref or be a slice"
*>
macro bool @is_cmp_key_fn(#key_fn = ..., #list = ...) @const
{
	$if !$defined(#key_fn):
		return true;
	$else
		$switch:
			$case @kindof(#key_fn) != FUNC: return false;
			$case $Typeof(#key_fn)::returns.kind != UNSIGNED_INT: return false;
			$default:
				$if @kindof(#list) == SLICE:
					$switch:
						$case $defined(#key_fn((#list)[0])): return true;
						$case $defined(#key_fn(&&((#list)[0]))): return true;
						$default: return false;
					$endswitch
				$else
					$switch:
						$case $defined(#key_fn((*#list)[0])): return true;
						$case $defined(#key_fn(&&((*#list)[0]))): return true;
						$default: return false;
					$endswitch
				$endif
		$endswitch
	$endif
}