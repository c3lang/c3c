// #opt: --use-stdlib=no
// #opt: --strip-unused=no
fn int test()
{
	void* x = (void*)&$eval($$FUNC);
	return 1;
}