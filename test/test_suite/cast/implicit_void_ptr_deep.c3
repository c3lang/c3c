// #opt: --use-stdlib=no
// #opt: --no-entry
fn void main()
{
	int** y;
	int* z;
	void** x = y;
	void** z2 = z; // #error: Implicitly casting
}