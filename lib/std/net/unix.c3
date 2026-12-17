module std::net::unix @feat(POSIX);
import std::net @public;
import std::io;

extern fn CInt unlink(ZString path) @private;
import std::net::os;

typedef UnixSocket = inline Socket;
typedef UnixServerSocket = inline Socket;
typedef UnixDatagramSocket = inline Socket;

const int MAX_PATH = 107;

fn Socklen_t encode_path(String path, char[128]* storage) @private
{
	*storage = { };
	(*storage)[0] = (char)os::AF_UNIX;
	(*storage)[1] = 0;
	mem::copy(&(*storage)[2], path.ptr, path.len);
	return (Socklen_t)(2 + path.len);
}

fn UnixSocket? new_unix_socket(NativeSocket sockfd) @private
{
	Socket socket = { .sock = sockfd };
	return (UnixSocket)socket;
}

<*
 Connect to a Unix domain stream socket at `path`.
*>
fn UnixSocket? connect(String path)
{
	if (path.len == 0 || path.len > MAX_PATH)
	{
		return net::INVALID_IP_STRING~;
	}
	NativeSocket sockfd = os::socket(os::AF_UNIX, os::SOCK_STREAM, (os::AIProtocol)0);
	if (!sockfd.is_valid()) return os::socket_error()~;
	char[128] storage;
	Socklen_t len = encode_path(path, &storage);
	if (os::connect(sockfd, (SockAddrPtr)&storage, len) != 0)
	{
		(void)sockfd.close();
		return os::socket_error()~;
	}
	return new_unix_socket(sockfd);
}

<*
 Listen on a Unix domain stream socket at `path`.
 The caller owns the socket file and should unlink it when done.
*>
fn UnixServerSocket? listen(String path, int backlog)
{
	if (path.len == 0 || path.len > MAX_PATH)
	{
		return net::INVALID_IP_STRING~;
	}
	NativeSocket sockfd = os::socket(os::AF_UNIX, os::SOCK_STREAM, (os::AIProtocol)0);
	if (!sockfd.is_valid()) return os::socket_error()~;
	char[128] storage;
	Socklen_t len = encode_path(path, &storage);
	if (os::bind(sockfd, (SockAddrPtr)&storage, len) != 0
		|| os::listen(sockfd, backlog) != 0)
	{
		fault err = os::socket_error();
		(void)sockfd.close();
		return err~;
	}
	Socket socket = { .sock = sockfd };
	return (UnixServerSocket)socket;
}

fn UnixSocket? accept(UnixServerSocket* server_socket)
{
	char[128] storage;
	Socklen_t len = storage.len;
	NativeSocket sockfd = os::accept(server_socket.sock,
		(SockAddrPtr)&storage, &len);
	if (!sockfd.is_valid()) return net::ACCEPT_FAILED~;
	return new_unix_socket(sockfd);
}

<*
 Bind a Unix domain datagram socket at `path`.
*>
fn UnixDatagramSocket? bind_datagram(String path)
{
	if (path.len == 0 || path.len > MAX_PATH)
	{
		return net::INVALID_IP_STRING~;
	}
	NativeSocket sockfd = os::socket(os::AF_UNIX, os::SOCK_DGRAM, (os::AIProtocol)0);
	if (!sockfd.is_valid()) return os::socket_error()~;
	char[128] storage;
	Socklen_t len = encode_path(path, &storage);
	if (os::bind(sockfd, (SockAddrPtr)&storage, len) != 0)
	{
		fault err = os::socket_error();
		(void)sockfd.close();
		return err~;
	}
	Socket socket = { .sock = sockfd };
	return (UnixDatagramSocket)socket;
}

fn sz? UnixDatagramSocket.send_to_path(&self, char[] bytes, String path)
{
	if (path.len == 0 || path.len > MAX_PATH)
	{
		return net::INVALID_IP_STRING~;
	}
	char[128] storage;
	Socklen_t len = encode_path(path, &storage);
	sz n = os::sendto(self.sock, bytes.ptr, (usz)bytes.len, 0,
		(SockAddrPtr)&storage, len);
	if (n < 0) return os::socket_error()~;
	return n;
}

struct UnixDatagram
{
	sz len;
	String from_path;
}

<*
 Receive one datagram, reporting the sender path (allocated with
 `allocator`, empty for unnamed senders).
*>
fn UnixDatagram? UnixDatagramSocket.recv_from_path(&self, char[] bytes,
	Allocator allocator)
{
	char[128] storage;
	Socklen_t len = storage.len;
	sz n = os::recvfrom(self.sock, bytes.ptr, (usz)bytes.len, 0,
		(SockAddrPtr)&storage, &len);
	if (n < 0) return os::socket_error()~;
	String from_path = "";
	if (len > 2)
	{
		from_path = ((String)storage[2:len - 2]).copy(allocator);
	}
	return { n, from_path };
}

<*
 Remove a Unix socket file.
*>
fn void? unlink_path(String path)
{
	if (unlink(path.zstr_tcopy()) != 0)
	{
		return net::GENERAL_ERROR~;
	}
}
