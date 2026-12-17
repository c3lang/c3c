module udpbindtest @test;
import std::net;
import std::net::udp;

fn void test_udp_bind_and_datagram() @feat(!EMSCRIPTEN)
{
	UdpSocket server = udp::bind("127.0.0.1", 0)!!;
	defer (void)server.close();
	ushort port = server.local_port()!!;
	test::gt(port, 0);

	UdpSocket client = udp::bind("127.0.0.1", 0)!!;
	defer (void)client.close();
	client.send_to("ping", net::loopback(port))!!;

	char[64] buffer;
	udp::Datagram datagram = server.recv_from(buffer[..])!!;
	test::eq((String)buffer[:datagram.len], "ping");
	test::@check(datagram.from.address.is_loopback());

	server.send_to("pong", datagram.from)!!;
	udp::Datagram reply = client.recv_from(buffer[..])!!;
	test::eq((String)buffer[:reply.len], "pong");
}
