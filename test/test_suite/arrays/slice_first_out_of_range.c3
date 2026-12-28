// #opt: --use-stdlib=no
fn void a()
{
	int b = a[0xd985852e855cab17..]; // #error: The index is out of range: it cannot fit in a 'sz' (long)
}