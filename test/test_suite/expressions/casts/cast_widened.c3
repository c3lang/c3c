// #opt: --use-stdlib=no
// #opt: --no-entry
module test;

fn void main()
{
	uint i;
	ulong a;
	ulong* haystack = &a;
	ulong* needle = &a;
    uint is_found = 0;
	is_found += (ulong)(haystack[0] == needle[0]);
    is_found += (ulong)(haystack[1] == needle[1]);
}