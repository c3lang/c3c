// #opt: --use-stdlib=no
interface IOp {
	int val; // #error: Interfaces can only have function
	int my_fn(); // missing fn
}