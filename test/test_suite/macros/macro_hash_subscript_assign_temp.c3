// #opt: --use-stdlib=no
// #opt: --no-entry
module test;
struct In { int[2] v; }
fn int In.get(&self, usz i) @operator([]) => self.v[i];
fn void In.set(&self, usz i, int x) @operator([]=) => self.v[i] = x;
fn usz In.len(&self) @operator(len) => 2;
struct OuterV { In[2] i; }
fn In OuterV.get(&self, usz i) @operator([]) => self.i[i];
fn usz OuterV.len(&self) @operator(len) => 2;

macro @set0(#x) { #x[0] = 3; } // #error: '@operator(&[])' is not defined for 'OuterV'

fn void main()
{
	OuterV ov;
	@set0(ov[1]);
}
