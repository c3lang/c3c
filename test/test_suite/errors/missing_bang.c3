// #opt: --use-stdlib=no

excuse FOO;

fn int? test()
{
	return FOO; // #error: You need to add a trailing
}