// #opt: --use-stdlib=no
module std::test;
uint[*] a = $$wstr32("\xC3"); // #error: Unparsable codepoint in string
uint[*] b = $$wstr32("\xC3A"); // #error: Unparsable codepoint in string
ushort[*] c = $$wstr16("\xC3"); // #error: Unparsable codepoint in string
uint[*] d = $$wstr32("é\xC3"); // #error: Unparsable codepoint in string
uint[*] e = $$wstr32("a\xE2\x82"); // #error: Unparsable codepoint in string
uint[*] f = $$wstr32("\xC3\xA9\xA9"); // #error: Unparsable codepoint in string
uint[*] g = $$wstr32("\x80"); // #error: Unparsable codepoint in string
uint[*] h = $$wstr32("\xC1\xBF"); // #error: Unparsable codepoint in string
uint[*] i = $$wstr32("\xE0\x80\xAF"); // #error: Unparsable codepoint in string
uint[*] j = $$wstr32("\xF0\x8F\xBF\xBF"); // #error: Unparsable codepoint in string
uint[*] k = $$wstr32("\xED\xA0\x80"); // #error: Unparsable codepoint in string
ushort[*] l = $$wstr16("\xED\xBF\xBF"); // #error: Unparsable codepoint in string
uint[*] m = $$wstr32("\xF4\x90\x80\x80"); // #error: Unparsable codepoint in string
uint[*] n = $$wstr32("\xF7\xBF\xBF\xBF"); // #error: Unparsable codepoint in string
uint[*] o = $$wstr32("\xF8\x88\x80\x80"); // #error: Unparsable codepoint in string
uint[*] p = $$wstr32("a\x80b"); // #error: Unparsable codepoint in string
