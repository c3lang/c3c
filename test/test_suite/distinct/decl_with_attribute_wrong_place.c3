// #opt: --use-stdlib=no
module foo;

typedef Int = int @structlike; // #error: Expected only attribute

fn int main() => 0;