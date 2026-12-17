module std::net;
import std::io;

<*
 An IP address together with a port, e.g. 127.0.0.1:7777 or [::1]:7777.
*>
struct SocketAddress (Printable)
{
	InetAddress address;
	ushort port;
}

fn SocketAddress socket_address(InetAddress address, ushort port) @inline
{
	return { address, port };
}

fn SocketAddress ipv4_address(char a, char b, char c, char d, ushort port)
{
	InetAddress address;
	address.ipv4.a = a;
	address.ipv4.b = b;
	address.ipv4.c = c;
	address.ipv4.d = d;
	return { address, port };
}

fn SocketAddress loopback(ushort port)
{
	return ipv4_address(127, 0, 0, 1, port);
}

fn SocketAddress any_address(ushort port)
{
	return ipv4_address(0, 0, 0, 0, port);
}

fn SocketAddress loopback6(ushort port)
{
	InetAddress address = { .is_ipv6 = true };
	address.ipv6arr[7].val = 1;
	return { address, port };
}

fn SocketAddress any6_address(ushort port)
{
	return { { .is_ipv6 = true }, port };
}

<*
 Parse an IP address, either IPv4 ("127.0.0.1") or IPv6 ("::1").
*>
fn InetAddress? inet_from_str(String s)
{
	foreach (c : s)
	{
		if (c == ':') return ipv6_from_str(s);
	}
	return ipv4_from_str(s);
}

<*
 Parse "127.0.0.1:7777" or "[::1]:7777".
*>
fn SocketAddress? socket_address_from_str(String s)
{
	if (s.len == 0) return INVALID_IP_STRING~;
	if (s[0] == '[')
	{
		sz close = s.len;
		for (sz i = 1; i < s.len; i++)
		{
			if (s[i] == ']')
			{
				close = i;
				break;
			}
		}
		if (close == s.len || close + 2 > s.len || s[close + 1] != ':')
		{
			return INVALID_IP_STRING~;
		}
		InetAddress address = ipv6_from_str(s[1:close - 1])!;
		ushort port = parse_port(s[close + 2..])!;
		return { address, port };
	}
	sz colon = s.len;
	for (sz i = s.len; i > 0; i--)
	{
		if (s[i - 1] == ':')
		{
			colon = i - 1;
			break;
		}
	}
	if (colon == s.len || colon == 0) return INVALID_IP_STRING~;
	InetAddress address = ipv4_from_str(s[:colon])!;
	ushort port = parse_port(s[colon + 1..])!;
	return { address, port };
}

fn ushort? parse_port(String s) @private
{
	if (s.len == 0 || s.len > 5) return INVALID_IP_STRING~;
	int port = 0;
	foreach (c : s)
	{
		if (c < '0' || c > '9') return INVALID_IP_STRING~;
		port = port * 10 + (c - '0');
	}
	if (port > 65535) return INVALID_IP_STRING~;
	return (ushort)port;
}

fn sz? SocketAddress.to_format(&self, Formatter* formatter) @dynamic
{
	if (self.address.is_ipv6)
	{
		return formatter.printf("[%s]:%d", self.address, self.port)!;
	}
	return formatter.printf("%s:%d", self.address, self.port)!;
}

fn String SocketAddress.to_string(&self, Allocator allocator)
{
	return string::format(allocator, "%s", *self);
}

fn String SocketAddress.to_tstring(&self)
{
	return string::format(tmem, "%s", *self);
}

fn bool InetAddress.is_private(InetAddress* addr)
{
	return addr.is_site_local();
}

fn bool InetAddress.is_global(InetAddress* addr)
{
	return !addr.is_loopback() && !addr.is_any_local()
		&& !addr.is_link_local() && !addr.is_site_local()
		&& !addr.is_multicast();
}

fn bool InetAddress.is_unspecified(InetAddress* addr)
{
	return addr.is_any_local();
}

fn bool InetAddress.equals(InetAddress* addr, InetAddress other)
{
	if (addr.is_ipv6 != other.is_ipv6) return false;
	return addr.ip6.val == other.ip6.val;
}

<*
 An IPv4 or IPv6 network in CIDR notation, e.g. 192.168.0.0/24.
*>
struct Cidr (Printable)
{
	InetAddress network;
	int prefix;
}

fn Cidr? cidr_from_str(String s)
{
	sz slash = s.len;
	for (sz i = 0; i < s.len; i++)
	{
		if (s[i] == '/')
		{
			slash = i;
			break;
		}
	}
	if (slash == s.len || slash == 0) return INVALID_IP_STRING~;
	InetAddress address = inet_from_str(s[:slash])!;
	String prefix_str = s[slash + 1..];
	if (prefix_str.len == 0 || prefix_str.len > 3)
	{
		return INVALID_IP_STRING~;
	}
	int prefix = 0;
	foreach (c : prefix_str)
	{
		if (c < '0' || c > '9') return INVALID_IP_STRING~;
		prefix = prefix * 10 + (c - '0');
	}
	int max_prefix = address.is_ipv6 ? 128 : 32;
	if (prefix > max_prefix) return INVALID_IP_STRING~;
	Cidr cidr = { address, prefix };
	cidr.network = cidr.network_address();
	return cidr;
}

fn uint128 Cidr.mask(&self)
{
	int bits = self.network.is_ipv6 ? 128 : 32;
	if (self.prefix == 0) return 0;
	uint128 mask = ((uint128)1 << self.prefix) - 1;
	return mask << (bits - self.prefix);
}

fn InetAddress Cidr.network_address(&self)
{
	InetAddress result = self.network;
	if (result.is_ipv6)
	{
		result.ip6.val &= self.mask();
	}
	else
	{
		result.ip4.val &= (uint)self.mask();
	}
	return result;
}

fn InetAddress Cidr.broadcast_address(&self)
{
	InetAddress result = self.network;
	if (result.is_ipv6)
	{
		result.ip6.val |= ~self.mask();
	}
	else
	{
		result.ip4.val |= ~(uint)self.mask();
	}
	return result;
}

fn bool Cidr.contains(&self, InetAddress address)
{
	if (address.is_ipv6 != self.network.is_ipv6) return false;
	if (address.is_ipv6)
	{
		return address.ip6.val & self.mask() == self.network.ip6.val;
	}
	return address.ip4.val & (uint)self.mask() == self.network.ip4.val;
}

fn ulong Cidr.host_count(&self)
{
	int bits = self.network.is_ipv6 ? 128 : 32;
	int host_bits = bits - self.prefix;
	if (host_bits >= 64) return ulong::max;
	return (ulong)1 << host_bits;
}

fn sz? Cidr.to_format(&self, Formatter* formatter) @dynamic
{
	return formatter.printf("%s/%d", self.network, self.prefix)!;
}

fn String Cidr.to_string(&self, Allocator allocator)
{
	return string::format(allocator, "%s", *self);
}

fn String Cidr.to_tstring(&self)
{
	return string::format(tmem, "%s", *self);
}
