// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
faultdef ABC, DEF, ZED;

<*
 @return? ABC
*>
fn int? only_abc() => ABC~;

<*
 @return? ABC, DEF
*>
fn int? abc_def() => DEF~;

fn int? undeclared() => ZED~;

<*
 @return? ABC
*>
macro int? @mac_abc()
{
	if (ABC) return ABC~;
	return 1;
}

<*
 @return? ZED
*>
macro int? @mac_zed()
{
	if (ZED) return ZED~;
	return 1;
}

<*
 @return? ABC
*>
fn int? ok_return() => only_abc();

<*
 @return? ABC
*>
fn int? ok_rethrow()
{
	only_abc()!;
	return 1;
}

<*
 @return? ABC
*>
fn int? ok_undeclared_callee()
{
	undeclared()!;
	return undeclared();
}

<*
 @return? ABC, DEF, ZED
*>
fn int? ok_superset()
{
	abc_def()!;
	@mac_zed()!;
	return @mac_abc();
}

<*
 @return? only_abc!
*>
fn int? ok_forwarded() => only_abc();

fn int? ok_no_contract()
{
	abc_def()!;
	return abc_def();
}

<*
 @return? ABC
*>
fn int? bad_return() => abc_def(); // #error: 'abc_def' may return 'DEF'

<*
 @return? ABC
*>
fn int? bad_rethrow()
{
	abc_def()!; // #error: 'abc_def' may return 'DEF'
	return 1;
}

<*
 @return? ABC
*>
fn int? bad_macro_return() => @mac_zed(); // #error: '@mac_zed' may return 'ZED'

<*
 @return? ABC
*>
fn int? bad_macro_rethrow()
{
	@mac_zed()!; // #error: '@mac_zed' may return 'ZED'
	return 1;
}

<*
 @return? ABC
*>
fn int? bad_const_rethrow()
{
	int x = ZED~!; // #error: This value does not match declared optional returns
	return x;
}

<*
 @return? ABC
*>
macro int? @bad_in_macro()
{
	abc_def()!; // #error: 'abc_def' may return 'DEF'
	return 1;
}

fn void main()
{
	(void)@bad_in_macro();
}
