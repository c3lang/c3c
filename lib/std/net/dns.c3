module std::net @feat(WIN32, POSIX);
import std::io;
import std::collections::list;
import std::core::env;
import std::net::os;

extern fn CInt getnameinfo(SockAddrPtr address, Socklen_t address_len,
	char* host, CUInt host_len, char* serv, CUInt serv_len, CInt flags)
	@cname(env::WIN32 ??? "getnameinfo" : "getnameinfo") @private;
extern fn CInt gethostname(char* name, sz len) @private;

const CInt NI_NUMERICHOST = 1;
const CInt NI_NUMERICSERV = 2;
const CInt NI_NAMEREQD = 4;

<*
 Resolve a host name to all of its IP addresses.
 The returned slice is allocated with `allocator`.
*>
fn InetAddress[]? resolve(String host, Allocator allocator)
{
	AddrInfo* ai = addrinfo(host, 0, os::AF_UNSPEC, os::SOCK_STREAM)!;
	defer os::freeaddrinfo(ai);
	List{InetAddress} addresses;
	addresses.init(allocator);
	defer addresses.free();
	AddrInfo* current = ai;
	while (current)
	{
		char[] storage = ((char*)current.ai_addr)[:current.ai_addrlen];
		if (current.ai_family == os::AF_INET
			|| current.ai_family == os::AF_INET6)
		{
			InetAddress address = decode_sockaddr(storage)!!;
			bool seen = false;
			foreach (existing : addresses)
			{
				if (existing.equals(address)) seen = true;
			}
			if (!seen) addresses.push(address);
		}
		current = current.ai_next;
	}
	if (addresses.len() == 0) return ADDRINFO_FAILED~;
	return addresses.to_array(allocator);
}

fn InetAddress[]? tresolve(String host) => resolve(host, tmem);

<*
 Resolve a host name to its first IP address.
*>
fn InetAddress? resolve_one(String host)
{
	InetAddress[] addresses = tresolve(host)!;
	return addresses[0];
}

<*
 Look up the host name for an IP address (reverse DNS).
 The returned string is allocated with `allocator`.
*>
fn String? reverse_lookup(InetAddress address, Allocator allocator)
{
	char[128] storage;
	Socklen_t len = encode_sockaddr(address, 0, &storage);
	char[1025] host;
	int err = getnameinfo((SockAddrPtr)&storage, len, &host[0],
		(CUInt)host.len, null, 0, NI_NAMEREQD);
	if (err != 0) return ADDRINFO_FAILED~;
	return ((ZString)&host[0]).str_view().copy(allocator);
}

fn String? treverse_lookup(InetAddress address)
{
	return reverse_lookup(address, tmem);
}

<*
 The local machine's host name, allocated with `allocator`.
*>
fn String? hostname(Allocator allocator)
{
	char[256] buffer;
	if (gethostname(&buffer[0], buffer.len) != 0)
	{
		return GENERAL_ERROR~;
	}
	buffer[255] = 0;
	return ((ZString)&buffer[0]).str_view().copy(allocator);
}

fn String? thostname() => hostname(tmem);

<*
 Encode an address and port as a native sockaddr in `storage`.
 Returns the sockaddr length.
*>
fn Socklen_t encode_sockaddr(InetAddress address, ushort port,
	char[128]* storage)
{
	*storage = { };
	$if env::DARWIN || env::BSD_FAMILY:
		(*storage)[0] = (char)(address.is_ipv6 ? 28 : 16);
		(*storage)[1] = (char)(address.is_ipv6
			? os::AF_INET6 : os::AF_INET);
	$else
		ushort family = (ushort)(address.is_ipv6
			? os::AF_INET6 : os::AF_INET);
		(*storage)[0] = (char)(family & 0xFF);
		(*storage)[1] = (char)(family >> 8);
	$endif
	(*storage)[2] = (char)(port >> 8);
	(*storage)[3] = (char)(port & 0xFF);
	if (address.is_ipv6)
	{
		mem::copy(&(*storage)[8], &address.ipv6, 16);
		return 28;
	}
	(*storage)[4] = address.ipv4.a;
	(*storage)[5] = address.ipv4.b;
	(*storage)[6] = address.ipv4.c;
	(*storage)[7] = address.ipv4.d;
	return 16;
}

fn SocketAddress? decode_socket_address(char[] storage)
{
	InetAddress address = decode_sockaddr(storage)!;
	ushort port = decode_port(storage)!;
	return { address, port };
}
