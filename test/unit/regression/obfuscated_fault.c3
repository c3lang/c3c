module obfuscated_fault;

faultdef VISIBLE;
faultdef SECRET @obfuscate;
faultdef OTHER_SECRET @obfuscate;

fn void names() @test
{
	fault visible = VISIBLE;
	fault secret = SECRET;
	fault other = OTHER_SECRET;
	fault none = {};
	assert(visible.description == "obfuscated_fault::VISIBLE");
	assert(secret.description == "<FAULT>");
	assert(none.description == "");
	assert(secret != other && secret == SECRET);
}
