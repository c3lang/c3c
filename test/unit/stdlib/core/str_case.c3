module str_case_test;

macro void @check(String $in, String $pascal, String $camel, String $snake, String $constant)
{
	$assert @str_pascalcase($in) == $pascal;
	$assert @str_camelcase($in) == $camel;
	$assert @str_snakecase($in) == $snake;
	$assert @str_constantcase($in) == $constant;
}

fn void str_case_conversions() @test
{
	@check("helloWorld", "HelloWorld", "helloWorld", "hello_world", "HELLO_WORLD");
	@check("helloworld", "Helloworld", "helloworld", "helloworld", "HELLOWORLD");
	@check("Hello_World", "HelloWorld", "helloWorld", "hello_world", "HELLO_WORLD");
	@check("hello_world", "HelloWorld", "helloWorld", "hello_world", "HELLO_WORLD");
	@check("HELLO_WORLD", "HelloWorld", "helloWorld", "hello_world", "HELLO_WORLD");
	@check("HTTPServer", "HttpServer", "httpServer", "http_server", "HTTP_SERVER");
	@check("getHTTP", "GetHttp", "getHttp", "get_http", "GET_HTTP");
	@check("parseHTTPResponse", "ParseHttpResponse", "parseHttpResponse", "parse_http_response", "PARSE_HTTP_RESPONSE");
	@check("h2ello_world_2", "H2elloWorld2", "h2elloWorld2", "h2ello_world_2", "H2ELLO_WORLD_2");
}

fn void str_case_spaces_pascal() @test
{
	$assert @str_pascalcase("HELLO WORLD") == "HelloWorld";
	$assert @str_camelcase("HELLO   WORLD") == "helloWorld";
}
