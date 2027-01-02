// Used by ci_tests.sh: the objects of two compilations with the files in different order must be
// interchangeable, so the names of lambdas may not depend on the order.
module lambda_mix;
import std::io;
import lambda_mix::shared;

fn int main()
{
	int one = one_result();
	int two = two_result();
	if (shared::pair({ 1, 2 })() + shared::pair({ 1, 2 })() != 6) return 1;
	if (shared::expanded("1")() + shared::expanded("1")() + shared::expanded("2")() != 4) return 1;
	io::printfn("lambda_mix: %s %s", one, two);
	return one == 101 && two == 102 ? 0 : 1;
}

module lambda_mix::shared;

alias IntFn = fn int();

macro IntFn pick(int $value) => fn int() => $value;
macro IntFn pair($values) => fn int() => $values[0] + $values[1];
macro IntFn expanded(String $body)
{
	$expand("IntFn f = fn int() => " +++ $body +++ ";");
	return f;
}
