// #opt: --use-stdlib=no
// #opt: --no-entry
<* @ensure return > 0 *> // #error: 'return' cannot be used when the macro does not return a value
macro void no_value(int x) { x++; }

fn void main()
{
	no_value(1);
}
