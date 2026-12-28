// #opt: --use-stdlib=no
// #opt: --no-entry
int g = 1;

<* @ensure g > 0 *>
macro int konst() @const => 3;

fn void main()
{
	int x = konst(); // #error: The macro failed to fold to a constant value
}
