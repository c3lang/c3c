module std::net::websocket @feat(WIN32, POSIX);
import std::net @public;
import std::net::tcp;
import std::net::url;
import std::io, std::time, libc;
import std::encoding::base64;
import std::hash::sha1;
import std::crypto::entropy;

excuse
{
	HANDSHAKE_FAILED,
	INVALID_FRAME,
	CONNECTION_CLOSED,
	UNSUPPORTED_SCHEME,
}

enum Opcode : char (char value)
{
	CONTINUATION { 0 },
	TEXT { 1 },
	BINARY { 2 },
	CLOSE { 8 },
	PING { 9 },
	PONG { 10 },
}

fn Opcode? opcode_from_value(char value) @private
{
	switch (value)
	{
		case 0: return CONTINUATION;
		case 1: return TEXT;
		case 2: return BINARY;
		case 8: return CLOSE;
		case 9: return PING;
		case 10: return PONG;
		default: return INVALID_FRAME~;
	}
}

struct Message
{
	Opcode opcode;
	char[] data;
}

struct Client
{
	TcpSocket socket;
	uint mask_counter;
}

<*
 Connect to a ws:// URL and perform the opening handshake.
 wss:// needs a TLS stack, which std::net does not provide yet.
*>
fn Client? connect(String url_string, Duration timeout
	= time::DURATION_ZERO)
{
	url::Url parsed = url::tparse(url_string)
		?? HANDSHAKE_FAILED~!;
	if (parsed.scheme != "ws") return UNSUPPORTED_SCHEME~;
	int port = parsed.port > 0 ? parsed.port : 80;
	TcpSocket socket = tcp::connect(parsed.host, port, timeout)!;
	if (timeout > time::DURATION_ZERO) socket.set_timeout(timeout)!;
	char[16] nonce;
	entropy::fill(nonce[..])!;
	String key = base64::tencode(nonce[..]);
	String path = parsed.path.len > 0 ? parsed.path : "/";
	DString out = dstring::temp();
	out.appendf("GET %s", path);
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
	out.append("Upgrade: websocket\r\n");
	out.append("Connection: Upgrade\r\n");
	out.appendf("Sec-WebSocket-Key: %s\r\n", key);
	out.append("Sec-WebSocket-Version: 13\r\n");
	out.append("\r\n");
	socket.write_all((char[])out.str_view())!;
	String status_line = socket.read_line(tmem)!;
	if (!status_line.contains(" 101 "))
	{
		(void)socket.close();
		return HANDSHAKE_FAILED~;
	}
	String expected = expected_accept(key);
	bool accept_ok = false;
	while (true)
	{
		String line = socket.read_line(tmem)!;
		if (line.len == 0) break;
		if (line.contains(expected)) accept_ok = true;
	}
	if (!accept_ok)
	{
		(void)socket.close();
		return HANDSHAKE_FAILED~;
	}
	char[4] seed;
	entropy::fill(seed[..])!;
	uint mask_seed = (uint)seed[0] << 24 | (uint)seed[1] << 16
		| (uint)seed[2] << 8 | (uint)seed[3];
	return { socket, mask_seed };
}

fn String expected_accept(String key) @private
{
	String combined = string::tformat(
		"%s258EAFA5-E914-47DA-95CA-C5AB0DC85B11", key);
	char[20] digest = sha1::hash((char[])combined);
	return base64::tencode(digest[..]);
}

fn void? Client.send_text(&self, String text)
{
	return self.send_frame(TEXT, (char[])text);
}

fn void? Client.send_binary(&self, char[] data)
{
	return self.send_frame(BINARY, data);
}

fn void? Client.ping(&self, char[] data = "")
{
	return self.send_frame(PING, data);
}

fn void? Client.pong(&self, char[] data = "")
{
	return self.send_frame(PONG, data);
}

fn void? Client.close(&self)
{
	(void)self.send_frame(CLOSE, "");
	return self.socket.close();
}

fn void? Client.send_frame(&self, Opcode opcode, char[] data)
{
	char[14] header;
	sz header_len = 2;
	header[0] = (char)(0x80 | opcode.value);
	if (data.len < 126)
	{
		header[1] = (char)(0x80 | (char)data.len);
	}
	else if (data.len <= 65535)
	{
		header[1] = (char)(0x80 | 126);
		header[2] = (char)(data.len >> 8);
		header[3] = (char)(data.len & 0xFF);
		header_len = 4;
	}
	else
	{
		header[1] = (char)(0x80 | 127);
		for (int i = 0; i < 8; i++)
		{
			header[2 + i] = (char)((ulong)data.len
				>> (56 - i * 8));
		}
		header_len = 10;
	}
	self.mask_counter = self.mask_counter * 1664525u + 1013904223u;
	char[4] mask = {
		(char)(self.mask_counter >> 24),
		(char)(self.mask_counter >> 16),
		(char)(self.mask_counter >> 8),
		(char)self.mask_counter
	};
	header[header_len:4] = mask[..];
	header_len += 4;
	self.socket.write_all(header[:header_len])!;
	char[] masked = mem::talloc_array(char, data.len);
	for (sz i = 0; i < data.len; i++)
	{
		masked[i] = data[i] ^ mask[i % 4];
	}
	if (data.len > 0) self.socket.write_all(masked)!;
}

<*
 Receive one message. Ping frames are answered automatically and
 not returned. Fragmented messages are reassembled.
 The data is allocated with `allocator`.
*>
fn Message? Client.receive(&self, Allocator allocator)
{
	char[] assembled = alloc::alloc_array(allocator, char, 4096);
	sz assembled_len = 0;
	Opcode message_opcode = TEXT;
	while (true)
	{
		char[2] header;
		if (catch err = self.socket.read_exactly(header[..]))
		{
			return CONNECTION_CLOSED~;
		}
		bool fin = (header[0] & 0x80) != 0;
		Opcode opcode = opcode_from_value(header[0] & 0x0F)!;
		bool masked = (header[1] & 0x80) != 0;
		ulong payload_len = (ulong)(header[1] & 0x7F);
		if (payload_len == 126)
		{
			char[2] extended;
			self.socket.read_exactly(extended[..])!;
			payload_len = (ulong)(char)extended[0] << 8
				| (ulong)(char)extended[1];
		}
		else if (payload_len == 127)
		{
			char[8] extended;
			self.socket.read_exactly(extended[..])!;
			payload_len = 0;
			for (int i = 0; i < 8; i++)
			{
				payload_len = payload_len << 8
					| (ulong)(char)extended[i];
			}
		}
		char[4] mask;
		if (masked) self.socket.read_exactly(mask[..])!;
		if (payload_len > 16 * 1024 * 1024) return INVALID_FRAME~;
		char[] payload = alloc::alloc_array(allocator, char,
			(sz)payload_len);
		if (payload_len > 0) self.socket.read_exactly(payload)!;
		if (masked)
		{
			for (sz i = 0; i < payload.len; i++)
			{
				payload[i] ^= mask[i % 4];
			}
		}
		switch (opcode)
		{
			case PING:
				self.pong(payload)!;
				continue;
			case PONG:
				continue;
			case CLOSE:
				return CONNECTION_CLOSED~;
			case TEXT:
			case BINARY:
				message_opcode = opcode;
			case CONTINUATION:
			default:
				return INVALID_FRAME~;
		}
		while (assembled_len + payload.len > assembled.len)
		{
			char[] bigger = alloc::alloc_array(allocator, char,
				assembled.len * 2);
			bigger[:assembled_len] = assembled[:assembled_len];
			assembled = bigger;
		}
		assembled[assembled_len:payload.len] = payload[..];
		assembled_len += payload.len;
		if (fin)
		{
			return { message_opcode, assembled[:assembled_len] };
		}
	}
}
