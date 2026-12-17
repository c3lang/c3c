module libc @feat(ANDROID);

// From Bionic's sys/stat.h.

alias Blksize_t = env::X86_64 ? long : CInt;
alias Nlink_t = env::X86_64 ? ulong : CUInt;
alias Blkcnt_t = long;
alias Ino_t = ulong;
alias Dev_t = ulong;
alias Mode_t = uint;
alias Ino64_t = ulong;
alias Blkcnt64_t = long;

struct Stat
{
	Dev_t      st_dev;
	Ino_t      st_ino    @feat(!ARM);
	ulong      __st_ino  @feat(ARM);
	Nlink_t    st_nlink  @feat(X86_64);
	Mode_t     st_mode;
	Nlink_t    st_nlink  @feat(!X86_64);
	Uid_t      st_uid;
	Gid_t      st_gid;
	Dev_t      st_rdev;
	long       __pad1    @feat(!X86_64);
	long       st_size;
	Blksize_t  st_blksize;
	Blkcnt_t   st_blocks;
	Time_t     st_atime;
	CLong      st_atime_nsec;
	Time_t     st_mtime;
	CLong      st_mtime_nsec;
	Time_t     st_ctime;
	CLong      st_ctime_nsec;
	long[3]    __unused  @feat(X86_64);
	CInt[2]    __unused  @feat(AARCH64);
	Ino_t      st_ino    @feat(ARM);
}

extern fn CInt stat(ZString path, Stat* stat);
extern fn CInt lstat(ZString path, Stat* stat);

extern fn CInt get_nprocs();
extern fn CInt get_nprocs_conf();
