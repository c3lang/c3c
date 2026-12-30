// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
$featdef XYZ;
const int FOO = 5;
fn int main()
{
	return 0;
}

module foo @feat(XYZ);
alias bar = module thirdparty;
import testme;