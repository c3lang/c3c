module std::net::udp @feat(WIN32, POSIX);
import std::net @public;
import std::core::env;
import std::net::os;

typedef UdpSocket = inline Socket;

fn UdpSocket? connect(String host, int port, SocketOption... options, IpProtocol ip_protocol = UNSPECIFIED)
{
	AddrInfo* ai =  net::addrinfo(host, port, ip_protocol.ai_family, os::SOCK_DGRAM)!;
	defer os::freeaddrinfo(ai);
	return connect_to(ai, ...options);
}

fn UdpSocket? connect_to(AddrInfo* ai, SocketOption... options)
{
	return (UdpSocket)net::connect_from_addrinfo(ai, options);
}

fn UdpSocket? connect_async(String host, int port, SocketOption... options, IpProtocol ip_protocol = UNSPECIFIED)
{
	AddrInfo* ai =  net::addrinfo(host, port, ip_protocol.ai_family, os::SOCK_DGRAM)!;
	defer os::freeaddrinfo(ai);
	return connect_async_to(ai, ...options);
}

fn UdpSocket? connect_async_to(AddrInfo* ai, SocketOption... options)
{
	return (UdpSocket)net::connect_async_from_addrinfo(ai, options);
}

<*
 Bind a UDP socket to a local address so it can receive datagrams.
 Use port 0 to let the OS pick a free port.
*>
fn UdpSocket? bind(String host, int port, SocketOption... options,
	IpProtocol ip_protocol = UNSPECIFIED)
{
	AddrInfo* ai = net::addrinfo(host, port, ip_protocol.ai_family,
		os::SOCK_DGRAM)!;
	defer os::freeaddrinfo(ai);
	return bind_to(ai, ...options);
}

fn UdpSocket? bind_to(AddrInfo* ai, SocketOption... options)
{
	$if env::WIN32:
		os::start_wsa()!;
	$endif
	net::@loop_over_addresses(ai; NativeSocket sockfd,
		AddrInfo* ai_candidate, bool *retain_socket)
	{
		net::apply_sockoptions(sockfd, options)!;
		if (!os::bind(sockfd, ai_candidate.ai_addr,
			ai_candidate.ai_addrlen))
		{
			*retain_socket = true;
			return (UdpSocket)net::new_socket(sockfd, ai_candidate);
		}
	};
	return os::socket_error()~;
}

<*
 Send one datagram to `destination`.
*>
fn sz? UdpSocket.send_to(&self, char[] bytes, SocketAddress destination)
{
	char[128] storage;
	Socklen_t len = net::encode_sockaddr(destination.address,
		destination.port, &storage);
	$if env::WIN32:
		sz n = os::sendto(self.sock, bytes.ptr, (CInt)bytes.len, 0,
			(SockAddrPtr)&storage, len);
	$else
		sz n = os::sendto(self.sock, bytes.ptr, (usz)bytes.len, 0,
			(SockAddrPtr)&storage, len);
	$endif
	if (n < 0) return os::socket_error()~;
	return n;
}

struct Datagram
{
	sz len;
	SocketAddress from;
}

<*
 Receive one datagram into `bytes`, reporting the sender.
*>
fn Datagram? UdpSocket.recv_from(&self, char[] bytes)
{
	char[128] storage;
	Socklen_t len = storage.len;
	$if env::WIN32:
		sz n = os::recvfrom(self.sock, bytes.ptr, (CInt)bytes.len, 0,
			(SockAddrPtr)&storage, &len);
	$else
		sz n = os::recvfrom(self.sock, bytes.ptr, (usz)bytes.len, 0,
			(SockAddrPtr)&storage, &len);
	$endif
	if (n < 0) return os::socket_error()~;
	SocketAddress from = net::decode_socket_address(storage[:len])!;
	return { n, from };
}

const CInt IPPROTO_IP_VALUE = 0;
const CInt IP_ADD_MEMBERSHIP_VALUE = env::LINUX || env::ANDROID ? 35 : 12;
const CInt IP_DROP_MEMBERSHIP_VALUE = env::LINUX || env::ANDROID ? 36 : 13;
const CInt IP_MULTICAST_TTL_VALUE = env::LINUX || env::ANDROID ? 33 : 10;
const CInt IP_MULTICAST_LOOP_VALUE = env::LINUX || env::ANDROID ? 34 : 11;

<*
 Join an IPv4 multicast group, e.g. 239.0.0.1.
*>
fn void? UdpSocket.join_multicast(&self, InetAddress group)
{
	return self.multicast_membership(group, IP_ADD_MEMBERSHIP_VALUE);
}

fn void? UdpSocket.leave_multicast(&self, InetAddress group)
{
	return self.multicast_membership(group, IP_DROP_MEMBERSHIP_VALUE);
}

fn void? UdpSocket.multicast_membership(&self, InetAddress group,
	CInt option)
{
	if (group.is_ipv6) return net::GENERAL_ERROR~;
	char[8] request;
	request[0] = group.ipv4.a;
	request[1] = group.ipv4.b;
	request[2] = group.ipv4.c;
	request[3] = group.ipv4.d;
	int err = os::setsockopt(self.sock, IPPROTO_IP_VALUE, option,
		&request, (Socklen_t)request.len);
	if (err != 0) return net::SOCKOPT_FAILED~;
}

fn void? UdpSocket.set_multicast_ttl(&self, int ttl)
{
	CInt value = ttl;
	int err = os::setsockopt(self.sock, IPPROTO_IP_VALUE,
		IP_MULTICAST_TTL_VALUE, &value, CInt::size);
	if (err != 0) return net::SOCKOPT_FAILED~;
}

fn void? UdpSocket.set_multicast_loop(&self, bool enabled)
{
	CInt value = (CInt)enabled;
	int err = os::setsockopt(self.sock, IPPROTO_IP_VALUE,
		IP_MULTICAST_LOOP_VALUE, &value, CInt::size);
	if (err != 0) return net::SOCKOPT_FAILED~;
}
