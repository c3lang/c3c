// #opt: --use-stdlib=no
// #opt: --no-entry
bool flag;

<* @ensure flag *>
macro get_list() { return { 1, 2 }; }

fn void main()
{
	int[2] a = get_list(); // #error: needs a runtime check, but the macro's result only exists at compile time
}
