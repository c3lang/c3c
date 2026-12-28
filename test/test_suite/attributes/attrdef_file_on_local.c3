// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
attrmacro @Fi = @tag("file", $$FILE);
attrmacro @Def(file = $$FILE) = @tag("file", file);

fn void main()
{
	int x @Fi = 1;
	int y @Def = 2;
	$assert $reflect(x).get_tag("file") == "attrdef_file_on_local.c3";
	$assert $reflect(y).get_tag("file") == "attrdef_file_on_local.c3";
}
