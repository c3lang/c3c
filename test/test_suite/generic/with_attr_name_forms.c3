// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
fn Type get(Type t) <Type> => t;
const SIZE <.get> = Type::size;
macro Type twice(Type t) <.get> => t + t;
alias Ptr <Other> = Other*;
struct Holder <.Ptr> { Ptr p; }

fn void main()
{
	$assert SIZE{int} == 4;
	int x = twice{int}(2) + get{int}(1);
	Holder{int} h;
	$assert $Typeof(h.p)::typeid == int*::typeid;
}
