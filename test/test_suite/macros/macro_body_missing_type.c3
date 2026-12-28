// #opt: --use-stdlib=no
// #opt: --no-entry
enum Foo
{
  A,
}

fn void main()
{
  @test(;$f)
  {
	Foo x = $f;
	int xd = $f; // #error: you can use an explicit cast or .ordinal
  };
}

macro @test(; @body(Foo $f))
{
  @body(A);
}