// #opt: --use-stdlib=no
import std::io;

 struct Test
 {
    int a, // #error: Did you accidentally use ','
    int b,
 }
