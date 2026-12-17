module std::net @feat(WIN32, POSIX);
import std::io, std::time, libc;
import std::core::env;
import std::net::os;

const CInt IPPROTO_TCP_VALUE = 6;
const CInt TCP_NODELAY_VALUE = 1;

struct NativeLinger @private
{
	CInt onoff;
	CInt seconds;
}

struct Linger
{
	bool enabled;
	int seconds;
}

fn void? Socket.set_non_blocking(&self, bool non_blocking)
{
	return self.sock.set_non_blocking(non_blocking);
}

<*
 Set how long reads and writes may block. Zero disables the timeout.
*>
fn void? Socket.set_timeout(&self, Duration timeout)
{
	self.set_read_timeout(timeout)!;
	return self.set_write_timeout(timeout);
}

fn void? Socket.set_read_timeout(&self, Duration timeout)
{
	return self.set_timeout_option(os::SO_RCVTIMEO, timeout);
}

fn void? Socket.set_write_timeout(&self, Duration timeout)
{
	return self.set_timeout_option(os::SO_SNDTIMEO, timeout);
}

fn void? Socket.set_timeout_option(&self, CInt option, Duration timeout)
{
	$if env::WIN32:
		CUInt ms = (CUInt)timeout.to_ms();
		int err = os::setsockopt(self.sock, os::SOL_SOCKET, option,
			&ms, CUInt::size);
	$else
		long ms = timeout.to_ms();
		long[2] timeval = { ms / 1000, (ms % 1000) * 1000 };
		int err = os::setsockopt(self.sock, os::SOL_SOCKET, option,
			&timeval, (Socklen_t)timeval.len * long::size);
	$endif
	if (err != 0) return SOCKOPT_FAILED~;
}

<*
 Disable Nagle's algorithm so small writes go out immediately.
 Only meaningful for TCP sockets.
*>
fn void? Socket.set_nodelay(&self, bool enabled)
{
	CInt flag = (CInt)enabled;
	int err = os::setsockopt(self.sock, IPPROTO_TCP_VALUE,
		TCP_NODELAY_VALUE, &flag, CInt::size);
	if (err != 0) return SOCKOPT_FAILED~;
}

fn bool? Socket.get_nodelay(&self)
{
	CInt flag;
	Socklen_t len = CInt::size;
	int err = os::getsockopt(self.sock, IPPROTO_TCP_VALUE,
		TCP_NODELAY_VALUE, &flag, &len);
	if (err != 0) return SOCKOPT_FAILED~;
	return (bool)flag;
}

fn void? Socket.set_send_buffer_size(&self, int bytes)
{
	return self.set_int_option(os::SO_SNDBUF, bytes);
}

fn void? Socket.set_receive_buffer_size(&self, int bytes)
{
	return self.set_int_option(os::SO_RCVBUF, bytes);
}

fn int? Socket.get_send_buffer_size(&self)
{
	return self.get_int_option(os::SO_SNDBUF);
}

fn int? Socket.get_receive_buffer_size(&self)
{
	return self.get_int_option(os::SO_RCVBUF);
}

fn void? Socket.set_int_option(&self, CInt option, int value)
{
	CInt flag = value;
	int err = os::setsockopt(self.sock, os::SOL_SOCKET, option,
		&flag, CInt::size);
	if (err != 0) return SOCKOPT_FAILED~;
}

fn int? Socket.get_int_option(&self, CInt option)
{
	CInt flag;
	Socklen_t len = CInt::size;
	int err = os::getsockopt(self.sock, os::SOL_SOCKET, option,
		&flag, &len);
	if (err != 0) return SOCKOPT_FAILED~;
	return flag;
}

fn void? Socket.set_linger(&self, Linger linger)
{
	NativeLinger native = { (CInt)linger.enabled, linger.seconds };
	int err = os::setsockopt(self.sock, os::SOL_SOCKET, os::SO_LINGER,
		&native, NativeLinger::size);
	if (err != 0) return SOCKOPT_FAILED~;
}

fn Linger? Socket.get_linger(&self)
{
	NativeLinger native;
	Socklen_t len = NativeLinger::size;
	int err = os::getsockopt(self.sock, os::SOL_SOCKET, os::SO_LINGER,
		&native, &len);
	if (err != 0) return SOCKOPT_FAILED~;
	return { (bool)native.onoff, native.seconds };
}

<*
 Bytes ready to read without blocking.
*>
fn long? Socket.available(&self) @dynamic
{
	$if env::WIN32:
		CULong count;
		if (os::ioctlsocket(self.sock, os::FIONREAD, &count) != 0)
		{
			return os::socket_error()~;
		}
		return (long)count;
	$else
		CInt count;
		if (libc::ioctl(self.sock, os::FIONREAD, &count) != 0)
		{
			return os::socket_error()~;
		}
		return (long)count;
	$endif
}

<*
 Write all of `bytes`, retrying partial writes.
*>
fn void? Socket.write_all(&self, char[] bytes)
{
	sz written = 0;
	while (written < bytes.len)
	{
		sz n = self.write(bytes[written..])!;
		if (n == 0) return WRITE_FAILED~;
		written += n;
	}
}

<*
 Read exactly `bytes.len` bytes. Fails if the peer closes early.
*>
fn void? Socket.read_exactly(&self, char[] bytes)
{
	sz read = 0;
	while (read < bytes.len)
	{
		sz n = self.read(bytes[read..])!;
		if (n == 0) return READ_FAILED~;
		read += n;
	}
}

<*
 Read until the peer closes the connection.
 The returned slice is allocated with `allocator`.
*>
fn char[]? Socket.read_all(&self, Allocator allocator)
{
	char[] buffer = alloc::alloc_array(allocator, char, 8192);
	sz len = 0;
	while (true)
	{
		if (len == buffer.len)
		{
			char[] bigger = alloc::alloc_array(allocator, char, buffer.len * 2);
			bigger[:len] = buffer[:len];
			buffer = bigger;
		}
		sz n = self.read(buffer[len..])!;
		if (n == 0) break;
		len += n;
	}
	return buffer[:len];
}

<*
 Read one line terminated by '\n' (the terminator is stripped,
 along with a preceding '\r'). Returns an empty string at EOF.
 The returned string is allocated with `allocator`.
*>
fn String? Socket.read_line(&self, Allocator allocator)
{
	char[] buffer = alloc::alloc_array(allocator, char, 256);
	sz len = 0;
	while (true)
	{
		char[1] one;
		sz n = self.read(one[..])!;
		if (n == 0) break;
		if (one[0] == '\n') break;
		if (len == buffer.len)
		{
			char[] bigger = alloc::alloc_array(allocator, char, buffer.len * 2);
			bigger[:len] = buffer[:len];
			buffer = bigger;
		}
		buffer[len++] = one[0];
	}
	if (len > 0 && buffer[len - 1] == '\r') len--;
	return (String)buffer[:len];
}

fn SocketAddress? Socket.peer_socket_address(&self)
{
	return { self.peer_address()!, self.peer_port()! };
}

fn SocketAddress? Socket.local_socket_address(&self)
{
	return { self.local_address()!, self.local_port()! };
}
