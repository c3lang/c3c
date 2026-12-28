// #opt: --use-stdlib=no
// #opt: --strip-unused=no

enum MyEnum : int
{
	V1,
}

fn int toInt(MyEnum value)
{
	return (int)value;
}

fn MyEnum toEnum(int value)
{
	return (MyEnum)value;
}

