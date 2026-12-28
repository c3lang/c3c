// #opt: --use-stdlib=no
// #opt: --no-entry

const FOO = (int128[0x40000000 - 1][1]) {}; // #error: This type would exceed max type size of 1 GB.

fn int main()
{
	return 0;
}
