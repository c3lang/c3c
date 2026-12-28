// #opt: --use-stdlib=no
// #opt: --no-entry
faultdef BAD;

<* @ensure return.len == 2 *>
macro get_list() { return { 1, 2 }; }

<* @ensure return > 0 *>
macro only_fault(x) { return BAD~; }

fn void main()
{
	int[2] a = get_list();
	int? b = only_fault(1);
}
