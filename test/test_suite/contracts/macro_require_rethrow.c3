// #opt: --use-stdlib=no
// #opt: --no-entry
int? h;

<* @require h! > 0 *> // #error: Rethrows using '!' is not allowed in contracts
macro int? rethrow(int x) => x;

fn void main()
{
	(void)rethrow(1);
}
