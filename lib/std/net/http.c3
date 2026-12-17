module std::net::http @feat(WIN32, POSIX);
import std::net @public;
import std::net::tcp;
import std::net::url;
import std::io, std::time;
import std::collections::list;

excuse
{
	INVALID_RESPONSE,
	INVALID_REQUEST,
	UNSUPPORTED_SCHEME,
	TOO_MANY_REDIRECTS,
	HEADER_TOO_LARGE,
}

struct Header
{
	String name;
	String value;
}

struct Response
{
	int status;
	String reason;
	Header[] headers;
	char[] body;
	Allocator allocator;
}

fn String Response.header(&self, String name)
{
	foreach (header : self.headers)
	{
		if (equals_ignore_case(header.name, name))
		{
			return header.value;
		}
	}
	return "";
}

fn void Response.free(&self)
{
	foreach (header : self.headers)
	{
		header.name.free(self.allocator);
		header.value.free(self.allocator);
	}
	alloc::free(self.allocator, self.headers.ptr);
	alloc::free(self.allocator, self.body.ptr);
	self.reason.free(self.allocator);
}

struct Request
{
	String method;
	String target;
	String version;
	Header[] headers;
	char[] body;
	Allocator allocator;
}

fn String Request.header(&self, String name)
{
	foreach (header : self.headers)
	{
		if (equals_ignore_case(header.name, name))
		{
			return header.value;
		}
	}
	return "";
}

fn void Request.free(&self)
{
	foreach (header : self.headers)
	{
		header.name.free(self.allocator);
		header.value.free(self.allocator);
	}
	alloc::free(self.allocator, self.headers.ptr);
	alloc::free(self.allocator, self.body.ptr);
	self.method.free(self.allocator);
	self.target.free(self.allocator);
	self.version.free(self.allocator);
}

struct ClientOptions
{
	Duration timeout;
	int max_redirects;
	Header[] headers;
}

fn Response? get(String url_string, Allocator allocator,
	ClientOptions options = { })
{
	return request("GET", url_string, "", allocator, options);
}

fn Response? post(String url_string, char[] body, Allocator allocator,
	ClientOptions options = { })
{
	return request("POST", url_string, body, allocator, options);
}

fn Response? put(String url_string, char[] body, Allocator allocator,
	ClientOptions options = { })
{
	return request("PUT", url_string, body, allocator, options);
}

fn Response? delete(String url_string, Allocator allocator,
	ClientOptions options = { })
{
	return request("DELETE", url_string, "", allocator, options);
}

fn Response? head(String url_string, Allocator allocator,
	ClientOptions options = { })
{
	return request("HEAD", url_string, "", allocator, options);
}

<*
 Perform an HTTP/1.1 request. Only http:// URLs are supported;
 https needs a TLS stack, which std::net does not provide yet.
 Redirects are followed up to `options.max_redirects` (default 5)
 for GET and HEAD.
*>
fn Response? request(String method, String url_string, char[] body,
	Allocator allocator, ClientOptions options = { })
{
	int max_redirects = options.max_redirects;
	if (max_redirects == 0) max_redirects = 5;
	String current_url = url_string;
	String current_method = method;
	char[] current_body = body;
	for (int redirects = 0; ; redirects++)
	{
		Response response = request_once(current_method, current_url,
			current_body, allocator, options)!;
		bool is_redirect = response.status == 301
			|| response.status == 302 || response.status == 303
			|| response.status == 307 || response.status == 308;
		if (!is_redirect) return response;
		String location = response.header("Location");
		if (location.len == 0) return response;
		if (!location.contains("://"))
		{
			url::Url base = url::tparse(current_url)
				?? INVALID_REQUEST~!;
			String prefix = string::tformat("%s://%s", base.scheme,
				base.host);
			if (base.port > 0)
			{
				prefix = string::tformat("%s:%d", prefix, base.port);
			}
			location = location.starts_with("/")
				? string::tformat("%s%s", prefix, location)
				: string::tformat("%s/%s", prefix, location);
		}
		if (redirects >= max_redirects)
		{
			return TOO_MANY_REDIRECTS~;
		}
		current_url = location;
		if (response.status == 303
			|| ((response.status == 301 || response.status == 302)
				&& current_method == "POST"))
		{
			current_method = "GET";
			current_body = "";
		}
	}
}

fn Response? request_once(String method, String url_string, char[] body,
	Allocator allocator, ClientOptions options) @private
{
	url::Url parsed = url::tparse(url_string)
		?? INVALID_REQUEST~!;
	if (parsed.scheme != "http") return UNSUPPORTED_SCHEME~;
	int port = parsed.port > 0 ? parsed.port : 80;
	Duration timeout = options.timeout;
	TcpSocket socket = tcp::connect(parsed.host, port, timeout)!;
	defer (void)socket.close();
	if (timeout > time::DURATION_ZERO) socket.set_timeout(timeout)!;
	String path = parsed.path.len > 0 ? parsed.path : "/";
	DString out = dstring::new_with_capacity(allocator, 1024);
	defer out.free();
	out.appendf("%s %s", method, path);
	if (parsed.query.len > 0) out.appendf("?%s", parsed.query);
	out.append(" HTTP/1.1\r\n");
	if (port == 80)
	{
		out.appendf("Host: %s\r\n", parsed.host);
	}
	else
	{
		out.appendf("Host: %s:%d\r\n", parsed.host, port);
	}
	out.append("User-Agent: c3-std-net\r\n");
	out.append("Accept: */*\r\n");
	out.append("Connection: close\r\n");
	foreach (header : options.headers)
	{
		out.appendf("%s: %s\r\n", header.name, header.value);
	}
	if (body.len > 0 || method == "POST" || method == "PUT")
	{
		out.appendf("Content-Length: %d\r\n", body.len);
	}
	out.append("\r\n");
	socket.write_all((char[])out.str_view())!;
	if (body.len > 0) socket.write_all(body)!;
	return read_response(&socket, allocator, method == "HEAD");
}

fn Response? read_response(TcpSocket* socket, Allocator allocator,
	bool no_body) @private
{
	String status_line = socket.read_line(allocator)!;
	if (status_line.len == 0) return INVALID_RESPONSE~;
	Response response = { .allocator = allocator };
	sz first_space = status_line.index_of(" ") ?? INVALID_RESPONSE~!;
	String rest = status_line[first_space + 1..];
	sz second_space = rest.index_of(" ") ?? rest.len;
	response.status = rest[:second_space].to_int()
		?? INVALID_RESPONSE~!;
	response.reason = second_space < rest.len
		? rest[second_space + 1..] : "";
	response.headers = read_headers(socket, allocator)!;
	if (no_body || response.status == 204 || response.status == 304)
	{
		response.body = "";
		return response;
	}
	String encoding = response.header("Transfer-Encoding");
	if (encoding.contains("chunked"))
	{
		response.body = read_chunked(socket, allocator)!;
		return response;
	}
	String length = response.header("Content-Length");
	if (length.len > 0)
	{
		sz count = (sz)(length.to_int()
			?? INVALID_RESPONSE~!);
		char[] body = alloc::alloc_array(allocator, char, count);
		if (count > 0) socket.read_exactly(body)!;
		response.body = body;
		return response;
	}
	response.body = socket.read_all(allocator)!;
	return response;
}

fn Header[]? read_headers(TcpSocket* socket, Allocator allocator)
	@private
{
	List{Header} headers;
	headers.init(allocator);
	for (int i = 0; i < 256; i++)
	{
		String line = socket.read_line(allocator)!;
		if (line.len == 0) return headers.to_array(allocator);
		sz colon = line.index_of(":") ?? INVALID_RESPONSE~!;
		String name = line[:colon].trim();
		String value = line[colon + 1..].trim();
		headers.push({ name, value });
	}
	return HEADER_TOO_LARGE~;
}

fn char[]? read_chunked(TcpSocket* socket, Allocator allocator)
	@private
{
	char[] buffer = alloc::alloc_array(allocator, char, 8192);
	sz len = 0;
	while (true)
	{
		String size_line = socket.read_line(allocator)!;
		sz semicolon = size_line.index_of(";") ?? size_line.len;
		sz chunk = (sz)parse_hex(size_line[:semicolon].trim())!;
		if (chunk == 0)
		{
			while (true)
			{
				String trailer = socket.read_line(allocator)!;
				if (trailer.len == 0) break;
			}
			break;
		}
		while (len + chunk > buffer.len)
		{
			char[] bigger = alloc::alloc_array(allocator, char,
				buffer.len * 2);
			bigger[:len] = buffer[:len];
			buffer = bigger;
		}
		socket.read_exactly(buffer[len:chunk])!;
		len += chunk;
		char[2] crlf;
		socket.read_exactly(crlf[..])!;
	}
	return buffer[:len];
}

fn ulong? parse_hex(String s) @private
{
	if (s.len == 0) return INVALID_RESPONSE~;
	ulong value = 0;
	foreach (c : s)
	{
		if (!c.is_xdigit()) return INVALID_RESPONSE~;
		value = value * 16
			+ (c <= '9' ? (ulong)(c - '0')
				: (ulong)((c | 32) - 'a' + 10));
	}
	return value;
}

struct Server
{
	TcpServerSocket socket;
}

fn Server? listen(String host, int port, int backlog = 128)
{
	TcpServerSocket socket = tcp::listen(host, port, backlog,
		REUSEADDR)!;
	return { socket };
}

fn ushort? Server.port(&self)
{
	return self.socket.local_port();
}

fn void? Server.close(&self)
{
	return self.socket.close();
}

struct Connection
{
	TcpSocket socket;
	Request request;
}

<*
 Accept one connection and parse its HTTP request.
*>
fn Connection? Server.accept(&self, Allocator allocator)
{
	TcpSocket socket = tcp::accept(&self.socket)!;
	String request_line = socket.read_line(allocator)
		?? INVALID_REQUEST~!;
	sz first_space = request_line.index_of(" ")
		?? INVALID_REQUEST~!;
	String rest = request_line[first_space + 1..];
	sz second_space = rest.index_of(" ") ?? rest.len;
	Request request = { .allocator = allocator };
	request.method = request_line[:first_space];
	request.target = rest[:second_space];
	request.version = second_space < rest.len
		? rest[second_space + 1..] : "";
	request.headers = read_headers(&socket, allocator)!;
	String length = request.header("Content-Length");
	if (length.len > 0)
	{
		sz count = (sz)(length.to_int()
			?? INVALID_REQUEST~!);
		char[] body = alloc::alloc_array(allocator, char, count);
		if (count > 0) socket.read_exactly(body)!;
		request.body = body;
	}
	return { socket, request };
}

fn void? Connection.respond(&self, int status, String content_type,
	char[] body, Header[] headers = { })
{
	DString out = dstring::new_with_capacity(self.request.allocator, 1024);
	defer out.free();
	out.appendf("HTTP/1.1 %d %s\r\n", status, status_reason(status));
	out.appendf("Content-Type: %s\r\n", content_type);
	out.appendf("Content-Length: %d\r\n", body.len);
	out.append("Connection: close\r\n");
	foreach (header : headers)
	{
		out.appendf("%s: %s\r\n", header.name, header.value);
	}
	out.append("\r\n");
	self.socket.write_all((char[])out.str_view())!;
	if (body.len > 0) self.socket.write_all(body)!;
	return self.socket.close();
}

fn String status_reason(int status)
{
	switch (status)
	{
		case 200: return "OK";
		case 201: return "Created";
		case 204: return "No Content";
		case 301: return "Moved Permanently";
		case 302: return "Found";
		case 303: return "See Other";
		case 304: return "Not Modified";
		case 307: return "Temporary Redirect";
		case 308: return "Permanent Redirect";
		case 400: return "Bad Request";
		case 401: return "Unauthorized";
		case 403: return "Forbidden";
		case 404: return "Not Found";
		case 405: return "Method Not Allowed";
		case 500: return "Internal Server Error";
		case 501: return "Not Implemented";
		case 503: return "Service Unavailable";
		default: return "Unknown";
	}
}

fn bool equals_ignore_case(String a, String b) @private
{
	if (a.len != b.len) return false;
	for (sz i = 0; i < a.len; i++)
	{
		if ((a[i] | 32) != (b[i] | 32)) return false;
	}
	return true;
}
