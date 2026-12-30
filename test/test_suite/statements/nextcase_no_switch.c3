// #opt: --use-stdlib=no
// #opt: --no-entry
fn void main()
{
	int x = 0;
	switch
	{
		case true:
			nextcase false; // #error: cannot be used with
		default:
			break;
	}
}