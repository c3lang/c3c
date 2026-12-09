// A slice parameter named after its module: its split C parameters must not hide the module's `ptr` and `len`.
module slice_param_name;

fn usz len() @noinline => 40;
fn usz ptr() @noinline => 2;
fn usz both(int[] slice_param_name) @noinline => len() + ptr() + slice_param_name.len;

module slice_param_name_test @test;
import slice_param_name;

fn void slice_param_named_as_module()
{
	int[3] a;
	assert(slice_param_name::both(a[..]) == 45);
}
