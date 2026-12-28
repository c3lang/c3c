// #opt: --use-stdlib=no
// #opt: --no-entry
module abc_faults;
excuse ABC;
<*
 @require a != ABC~! *> // #error: Rethrows using '!' is not allowed in contracts
fn void? test(int a)
{
}

<* @ensure return != ABC~! *> // #error: Rethrows using '!' is not allowed in contracts
fn int? hello()
{
	return 0;
}

fn void main()
{
	test(3);
	hello();
}