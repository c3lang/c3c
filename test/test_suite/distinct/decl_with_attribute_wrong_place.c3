// #opt: --use-stdlib=no
module foo;

typedef Int = int @structlike; // #error: Expected only attribute '@align' here
typedef Int2 = int @simd; // #error: Expected only attribute '@align' here

fn int main() => 0;