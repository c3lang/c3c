module typeid_type_info;

interface Named
{
	fn int id() @optional;
}

struct Base (Named)
{
	int a;
	int b;
}
fn int Base.id(&self) @dynamic => self.a;

typedef Plain = Base;
typedef Inlined = inline Base;
struct Sub
{
	inline Base base;
	int c;
}
enum Hidden @obfuscate { ONE, TWO }

fn bool has_id(Named value) @noinline => &value.id != null;
fn int id_of(Named value) @noinline => value.id();
fn typeid opaque(typeid type) @noinline => type;

fn void methods_follow_inline_only() @test
{
	Base base = { 1, 2 };
	Plain plain = { 3, 4 };
	Inlined inlined = { 5, 6 };
	Sub sub = { { 7, 8 }, 9 };
	test::eq(id_of(&base), 1);
	test::eq(id_of(&inlined), 5);
	test::eq(id_of(&sub), 7);
	assert(!has_id((Named)(any)&plain));
}

fn void parent() @test
{
	assert(opaque(Inlined).parent == Base);
	assert(opaque(Sub).parent == Base);
	assert(opaque(Plain).parent == void);
	assert(opaque(Plain).inner == Base);
}

fn void void_size() @test
{
	test::eq(opaque(void).size, 1);
}

fn void obfuscated_names() @test
{
	String[] names = opaque(Hidden).names;
	test::eq(names.len, 2);
	Hidden two = TWO;
	test::eq(names[1], two.description);
	assert(names[1] != "TWO");
	assert(names[0] != names[1]);
}
