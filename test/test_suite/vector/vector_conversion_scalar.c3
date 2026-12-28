// #opt: --use-stdlib=no
// #opt: --no-entry
// #deprecation: no
fn void test2(int[<2>] x) {}
fn void main()
{
  int one = 1;
  int[<2>] y = 1;
  y[..] = 3;
  y.xxy = 3;       // #error: cannot use swizzling
  y *= 2;
  y = 3;
  test2(3);
  y = one;
  test2(one);
  int[<2>] z = one;
}
