module nettest @test;
import std::net;

fn void test_ipv4toint()
{
	assert(net::ipv4toint("1.2.3.4")!! == 0x01020304);
	assert(net::ipv4toint("255.255.255.255")!! == 0xFFFFFFFF);
	assert(@catch(net::ipv4toint("1.2.3.256")));
	assert(@catch(net::ipv4toint("1.256.1.1")));
	assert(@catch(net::ipv4toint("256.1.1.1")));
	assert(@catch(net::ipv4toint("1.2.3.4294967297")));
}
