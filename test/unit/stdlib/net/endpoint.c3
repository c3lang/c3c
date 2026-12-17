module endpointtest @test;
import std::net;

fn void test_socket_address_parse()
{
	SocketAddress addr = net::socket_address_from_str("127.0.0.1:7777")!!;
	test::eq(addr.port, 7777);
	test::@check(addr.address.is_loopback());
	test::eq(addr.to_tstring(), "127.0.0.1:7777");

	SocketAddress addr6 = net::socket_address_from_str("[::1]:80")!!;
	test::eq(addr6.port, 80);
	test::@check(addr6.address.is_ipv6);
	test::@check(addr6.address.is_loopback());

	test::@error(net::socket_address_from_str("127.0.0.1"));
	test::@error(net::socket_address_from_str("127.0.0.1:99999"));
	test::@error(net::socket_address_from_str("999.0.0.1:80"));
}

fn void test_inet_from_str()
{
	test::@check(net::inet_from_str("10.0.0.1")!!.is_private());
	test::@check(net::inet_from_str("8.8.8.8")!!.is_global());
	test::@check(net::inet_from_str("::1")!!.is_loopback());
	test::@error(net::inet_from_str("not-an-ip"));
}

fn void test_cidr()
{
	Cidr cidr = net::cidr_from_str("192.168.1.50/24")!!;
	test::eq(cidr.to_tstring(), "192.168.1.0/24");
	test::eq(cidr.broadcast_address().to_tstring(), "192.168.1.255");
	test::@check(cidr.contains(net::ipv4_from_str("192.168.1.99")!!));
	test::@check(!cidr.contains(net::ipv4_from_str("192.168.2.1")!!));
	test::eq(cidr.host_count(), (ulong)256);
	test::@error(net::cidr_from_str("192.168.1.0/33"));
}
