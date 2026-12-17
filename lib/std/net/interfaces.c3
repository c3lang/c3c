module std::net @feat(POSIX);
import std::io;
import std::collections::list;
import std::net::os;

struct IfAddrs @private
{
	IfAddrs* next;
	ZString name;
	CUInt flags;
	SockAddrPtr addr;
	SockAddrPtr netmask;
	SockAddrPtr broadaddr;
	void* data;
}

extern fn CInt getifaddrs(IfAddrs** ifap) @private;
extern fn void freeifaddrs(IfAddrs* ifa) @private;

const CUInt IFF_UP = 0x1;
const CUInt IFF_BROADCAST = 0x2;
const CUInt IFF_LOOPBACK = 0x8;
const CUInt IFF_POINTOPOINT = 0x10;
const CUInt IFF_RUNNING = 0x40;
const CUInt IFF_MULTICAST = 0x1000;

struct Interface
{
	String name;
	InetAddress address;
	InetAddress netmask;
	bool up;
	bool running;
	bool loopback;
	bool broadcast;
	bool multicast;
}

<*
 List local network interfaces with their IP addresses.
 Names and the returned slice are allocated with `allocator`.
*>
fn Interface[]? interfaces(Allocator allocator)
{
	IfAddrs* list_head;
	if (getifaddrs(&list_head) != 0) return GENERAL_ERROR~;
	defer freeifaddrs(list_head);
	List{Interface} result;
	result.init(allocator);
	IfAddrs* current = list_head;
	while (current)
	{
		if (current.addr)
		{
			ushort family = *(ushort*)current.addr;
			if (family == (ushort)os::AF_INET
				|| family == (ushort)os::AF_INET6)
			{
				sz addr_len = family == (ushort)os::AF_INET
					? 16 : 28;
				char[] storage = ((char*)current.addr)[:addr_len];
				{
					InetAddress address = decode_sockaddr(storage)!!;
					InetAddress netmask;
					if (current.netmask)
					{
						char[] mask_storage =
							((char*)current.netmask)[:addr_len];
						netmask = decode_sockaddr(mask_storage)
							?? { };
					}
					result.push({
						.name = current.name.str_view()
							.copy(allocator),
						.address = address,
						.netmask = netmask,
						.up = (current.flags & IFF_UP) != 0,
						.running = (current.flags
							& IFF_RUNNING) != 0,
						.loopback = (current.flags
							& IFF_LOOPBACK) != 0,
						.broadcast = (current.flags
							& IFF_BROADCAST) != 0,
						.multicast = (current.flags
							& IFF_MULTICAST) != 0,
					});
				}
			}
		}
		current = current.next;
	}
	return result.to_array(allocator);
}

fn Interface[]? tinterfaces() => interfaces(tmem);
