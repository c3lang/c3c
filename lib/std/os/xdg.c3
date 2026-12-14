module std::os::posix @feat(POSIX);
import std::io, std::os::env;

fn String? xdg_cache_dir(Allocator allocator) => _xdg_base_dir(allocator, "XDG_CACHE_HOME", ".cache");

fn String? xdg_data_dir(Allocator allocator) => _xdg_base_dir(allocator, "XDG_DATA_HOME", ".local/share");

fn String? xdg_config_dir(Allocator allocator) => _xdg_base_dir(allocator, "XDG_CONFIG_HOME", ".config");

fn String? xdg_user_dir_lookup(Allocator allocator, String type) => @pool()
{
	String home = env::tget_var("HOME")!;
	String config_file @noinit;
	if (try String config_home = env::tget_var("XDG_CONFIG_HOME") && config_home.len)
	{
		config_file = config_home.tconcat("/user-dirs.dirs");
	}
	else
	{
		config_file = home.tconcat("/.config/user-dirs.dirs");
	}
	File f = file::open(config_file, "r")!;
	defer (void)f.close();
	return _parse_xdg_config(allocator, &f, home, type);
}



// --- helpers

fn String? _xdg_base_dir(Allocator allocator, String env_var, String fallback) @private
{
	if (try String dir = env::tget_var(env_var) && dir.len && dir[0] == '/')
	{
		return dir.copy(allocator);
	}
	String home = env::tget_var("HOME")!;
	return string::format(allocator, "%s/%s", home, fallback);
}

fn String? _parse_xdg_config(Allocator allocator, InStream file, String home, String type) @private
{
	String match;
	bool found;
	while (try line = io::treadline(file))
	{
		line = line.trim();
		if (!line.starts_with("XDG_")) continue;
		line = line[4..];
		if (!line.starts_with(type)) continue;
		line = line[type.len..];
		if (!line.starts_with("_DIR")) continue;
		line = line[4..].trim();
		if (!line.starts_with("=")) continue;
		line = line[1..].trim();
		if (line.len < 2 || line[0] != '"' || line[^1] != '"') continue;
		line = line[1..^2];
		if (!line.starts_with("$HOME/") && !line.starts_with("/")) continue;
		match = line;
		found = true;
	}
	if (!found) return io::PATH_COULD_NOT_BE_FOUND~;
	DString str = dstring::temp_with_capacity(home.len + match.len);
	if (match.starts_with("$HOME/"))
	{
		str.append_string(home);
		match = match[5..];
	}
	sz len = match.len;
	for (sz i = 0; i < len; i++)
	{
		if (match[i] == '\\' && i + 1 < len) i++;
		str.append_char(match[i]);
	}
	return str.copy_str(allocator);
}