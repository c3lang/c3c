// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
alias Getter <Type> = fn Type(String);

struct Flag <Type>
{
	Getter{Type} getter;
	Type value;
}

struct Wrap <Type>
{
	Type* ptr;
}

struct Parser
{
	Wrap{Flag{any}} flags;
}

fn void main()
{
	Parser p;
}
