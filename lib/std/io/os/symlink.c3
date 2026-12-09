module std::io::os;
import libc;
import std::io::path;
import std::os::win32;
import std::os::posix;

const MAX_LINK_LEN = 64 * 1024;

fn void? native_symlink(String target, Path link) @feat(POSIX) => @stack_mem(1024; smem)
{
	if (posix::symlink(target.zstr_copy(smem), link.zstr_copy(smem)))
	{
		switch (libc::errno())
		{
			case EEXIST: return io::ALREADY_EXISTS~;
			case EACCES: case EPERM: case EROFS: case EFAULT: return io::NO_PERMISSION~;
			case ENAMETOOLONG: return io::NAME_TOO_LONG~;
			case ENOTDIR: return io::FILE_NOT_FOUND~;
			case ENOENT: return io::PARENT_DIR_MISSING~;
			case EDQUOT: case ENOSPC: return io::OUT_OF_SPACE~;
			case ELOOP: return io::SYMLINK_FAILED~;
			default: return io::GENERAL_ERROR~;
		}
	}
}

fn void? native_symlink(String target, Path link) @feat(WIN32) => @stack_mem(2048; smem)
{
	// Windows does not translate '/' in link targets, and needs to know up front whether
	// the target is a directory. A relative target is relative to the directory of the link.
	target = target.replace(smem, "/", "\\");
	bool link_relative = target[0] != '\\' && (target.len < 2 || target[1] != ':');
	bool is_dir = native_is_dir(link_relative ? string::format(smem, "%s\\%s", link.dirname(), target) : target);
	Win32_DWORD flags = is_dir ? win32::SYMBOLIC_LINK_FLAG_DIRECTORY : 0;
	Char16[] link16 = link.to_utf16(smem)!;
	Char16[] target16 = target.to_utf16(smem)!;
	if (win32::createSymbolicLinkW(link16, target16, flags | win32::SYMBOLIC_LINK_FLAG_ALLOW_UNPRIVILEGED_CREATE)) return;
	Win32_DWORD error = win32::getLastError();
	// Older Windows versions reject the unprivileged flag, retry without it.
	if (error == win32::ERROR_INVALID_PARAMETER)
	{
		if (win32::createSymbolicLinkW(link16, target16, flags)) return;
		error = win32::getLastError();
	}
	switch (error)
	{
		case win32::ERROR_ALREADY_EXISTS:
		case win32::ERROR_FILE_EXISTS:
			return io::ALREADY_EXISTS~;
		case win32::ERROR_ACCESS_DENIED:
		case win32::ERROR_PRIVILEGE_NOT_HELD:
			return io::NO_PERMISSION~;
		case win32::ERROR_FILE_NOT_FOUND:
			return io::FILE_NOT_FOUND~;
		case win32::ERROR_PATH_NOT_FOUND:
			return io::PARENT_DIR_MISSING~;
		default:
			return io::GENERAL_ERROR~;
	}
}

fn void? native_symlink(String target, Path link) @weak
{
	return io::UNSUPPORTED_OPERATION~;
}

fn String? native_readlink(Allocator allocator, Path link) @feat(POSIX) => @stack_mem(2048; smem)
{
	ZString link_z = link.zstr_copy(smem);
	sz size = 256;
	char[] buffer = alloc::alloc_array_try(smem, char, size)!;
	while (true)
	{
		sz len = libc::readlink(link_z, buffer.ptr, size);
		if (len < 0)
		{
			switch (libc::errno())
			{
				case EINVAL: return io::FILE_NOT_VALID~;
				case EACCES:
				case EPERM: return io::NO_PERMISSION~;
				case ENAMETOOLONG: return io::NAME_TOO_LONG~;
				case ENOTDIR:
				case ENOENT: return io::FILE_NOT_FOUND~;
				case ELOOP: return io::SYMLINK_FAILED~;
				default: return io::GENERAL_ERROR~;
			}
		}
		// A full buffer means the target may have been truncated.
		if (len < size) return ((String)buffer[:len]).copy(allocator);
		if (size >= MAX_LINK_LEN) return io::NAME_TOO_LONG~;
		size *= 2;
		buffer = alloc::alloc_array_try(smem, char, size)!;
	}
}

fn String? native_readlink(Allocator allocator, Path link) @feat(WIN32) => @stack_mem(2048; smem)
{
	Win32_HANDLE handle = win32::createFileW(
		link.to_utf16(smem)!, 0, win32::FILE_SHARE_READ | win32::FILE_SHARE_WRITE | win32::FILE_SHARE_DELETE, null,
		win32::OPEN_EXISTING, win32::FILE_FLAG_OPEN_REPARSE_POINT | win32::FILE_FLAG_BACKUP_SEMANTICS, null);
	if (handle == win32::INVALID_HANDLE_VALUE)
	{
		switch (win32::getLastError())
		{
			case win32::ERROR_ACCESS_DENIED: return io::NO_PERMISSION~;
			case win32::ERROR_FILE_NOT_FOUND:
			case win32::ERROR_PATH_NOT_FOUND: return io::FILE_NOT_FOUND~;
			default: return io::GENERAL_ERROR~;
		}
	}
	defer win32::closeHandle(handle);
	char[] buffer = alloc::alloc_array_try(smem, char, win32::MAXIMUM_REPARSE_DATA_BUFFER_SIZE)!;
	Win32_DWORD returned;
	if (!win32::deviceIoControl(handle, win32::FSCTL_GET_REPARSE_POINT, null, 0, buffer.ptr, (Win32_DWORD)buffer.len, &returned, null))
	{
		switch (win32::getLastError())
		{
			case win32::ERROR_NOT_A_REPARSE_POINT: return io::FILE_NOT_VALID~;
			case win32::ERROR_ACCESS_DENIED: return io::NO_PERMISSION~;
			default: return io::GENERAL_ERROR~;
		}
	}
	Win32_REPARSE_SYMLINK_BUFFER* data = (Win32_REPARSE_SYMLINK_BUFFER*)buffer;
	Char16* names;
	switch (data.reparseTag)
	{
		case win32::IO_REPARSE_TAG_SYMLINK:
			names = &data.pathBuffer[0];
		case win32::IO_REPARSE_TAG_MOUNT_POINT:
			names = &((Win32_REPARSE_MOUNT_POINT_BUFFER*)buffer).pathBuffer[0];
		default:
			return io::FILE_NOT_VALID~;
	}
	Char16[] name;
	if (data.printNameLength)
	{
		name = names[data.printNameOffset / 2 : data.printNameLength / 2];
	}
	else
	{
		name = names[data.substituteNameOffset / 2 : data.substituteNameLength / 2];
		// Strip the NT namespace prefix "\??\"
		if (name.len >= 4 && name[0] == '\\' && name[1] == '?' && name[2] == '?' && name[3] == '\\') name = name[4..];
	}
	return string::from_utf16(allocator, name);
}

fn String? native_readlink(Allocator allocator, Path link) @weak
{
	return io::UNSUPPORTED_OPERATION~;
}
