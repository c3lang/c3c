module const_slice_subscripts;
struct Foo { int[] s; int[2] a; }
const Foo[] FS = { { { 5, 6 }, { 1, 2 } }, { { 7, 8, 9 }, { 3, 4 } } };
const int[][] NS = { { 1, 2 }, { 3 } };
macro @sum($nodes)
{
	int $sum = 0;
	$for var $i = 0; $i < $nodes.len; $i++:
		var $n = $nodes[$i];
		$sum += $n.s[0] + $n.a[1];
		var $t = $n.s;
		$sum += $t[1];
	$endfor
	return $sum;
}
int g1 = NS[0][1];
int g2 = FS[1].s[2];
int[] g3 = FS[1].s;
int[2] g4 = FS[1].a;
int g5 = @sum(FS);
fn void subscripts() @test
{
	var $n = NS;
	var $m = $n[0];
	var $k = $n[1][0];
	assert($m[1] == 2 && $k == 3);
	var $f = FS;
	var $s = $f[1].s[^1];
	var $q = (Foo[]){ $f[1], { $f[0].s, $f[1].a } };
	assert($s == 9 && $q[1].s[1] == 6 && $q[1].a[0] == 3);
	assert(g1 == 2 && g2 == 9 && g3[1] == 8 && g4[1] == 4 && g5 == 5 + 2 + 6 + 7 + 4 + 8);
}
