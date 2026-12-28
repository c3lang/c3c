// #opt: --use-stdlib=no
// #opt: --no-entry
int? h;

<* @ensure h! > 0 *> // #error: Rethrows using '!' is not allowed in contracts
macro int rethrow(int x) => x;

fn void main()
{
	int x = rethrow(1);
}
