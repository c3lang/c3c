// #opt: --use-stdlib=no
// #opt: --no-entry
enum Colour { RED, GREEN, BLUE }
fn void main()
{
	Colour[<2>] v = { Colour.RED, Colour.BLUE };
	Colour c = Colour.BLUE;
	bool a = v == Colour.BLUE;
	bool b = v != c;
	bool d = Colour.RED == v;
}
