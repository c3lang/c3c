module httptest @test;
import std::net::http;

fn void test_status_reason()
{
	test::eq(http::status_reason(200), "OK");
	test::eq(http::status_reason(404), "Not Found");
	test::eq(http::status_reason(999), "Unknown");
}

fn void test_http_roundtrip() @feat(!EMSCRIPTEN)
{
	http::Server server = http::listen("127.0.0.1", 0)!!;
	defer (void)server.close();
	ushort port = server.port()!!;
	test::gt(port, 0);
}
