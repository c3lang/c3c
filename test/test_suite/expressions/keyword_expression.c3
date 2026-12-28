// #opt: --use-stdlib=no
import std;
fn int main()
{
	return default; // #error: 'default' is a keyword and not an expression, it can't be used here.
}