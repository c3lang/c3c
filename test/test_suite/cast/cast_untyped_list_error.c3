// #opt: --use-stdlib=no
// #opt: --no-entry
module testing;

fn void main()
{
	(void){}; // #error: You cannot use 'void' with an initializer list
}