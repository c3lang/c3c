// #opt: --use-stdlib=no
enum Colour { RED, GREEN, BLUE }
enum Other { XX, YY }
fn void other_enum() { Colour[<2>] v = Other.YY; } // #error: can only be cast to an int type
fn void int_literal() { Colour[<2>] v = 1; } // #error: explicit cast
fn void int_value() { int i = 1; Colour[<2>] v = i; } // #error: explicit cast
fn void to_int_vector() { int[<2>] v = Colour.RED; } // #error: It is not possible to cast 'Colour' to 'int[<2>]'
fn void to_float_vector() { float[<2>] v = Colour.RED; } // #error: can only be cast to an int type
fn void vector_to_scalar() { Colour[<2>] v = { Colour.RED, Colour.RED }; Colour c = v; } // #error: You cannot cast 'Colour[<2>]' to 'Colour'
fn void int_vec_to_enum_vec() { int[<2>] iv = { 0, 1 }; Colour[<2>] v = iv; } // #error: explicit cast
fn void enum_vec_to_int_vec() { Colour[<2>] v = { Colour.RED, Colour.RED }; int[<2>] iv = v; } // #error: explicit cast
fn void ordinal_out_of_range() { Colour[<2>] v = (Colour[<2>])3; } // #error: exceeds the max ordinal
