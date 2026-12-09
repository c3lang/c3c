module std::io::symlink_test @test @feat(LINUX, DARWIN, ANDROID, BSD, WIN32);
import std::io, std::math;

macro Path temp_name(String prefix)
{
	return path::temp_directory(tmem).tappend(string::tformat("%s_%x", prefix, rand(0xFFFFFFF)))!!;
}

<*
 Windows needs Developer Mode or elevated privileges to create links, so skip the test without them.
*>
macro bool make_link(String target, Path link)
{
	fault e = @catch(path::symlink(target, link));
	if (env::WIN32 && e == io::NO_PERMISSION) return false;
	assert(!e, "symlink failed: %s", e);
	return true;
}

macro void remove_dir_link(Path link)
{
	$if env::WIN32:
		(void)path::rmdir(link);
	$else
		(void)file::delete((String)link);
	$endif
}

macro String native_separators(String s) => env::WIN32 ? s.treplace("/", "\\") : s;

fn void test_symlink_file()
{
	Path target = temp_name("c3_symlink_target");
	Path link = temp_name("c3_symlink_link");

	file::save((String)target, "test")!!;
	defer (void)file::delete((String)target);

	if (!make_link((String)target, link)) return;
	defer (void)file::delete((String)link);

	assert(path::is_link(link));
	assert(!path::is_link(target));
	assert(path::treadlink(link)!! == (String)target);
	assert(path::treadlink((String)link)!! == (String)target);
	assert(file::load_temp((String)link)!! == "test");

	assert(@catch(path::symlink(target, link)) == io::ALREADY_EXISTS);
	assert(@catch(path::treadlink(target)) == io::FILE_NOT_VALID);
	assert(@catch(path::treadlink("/this/file/does/not/exist")) == io::FILE_NOT_FOUND);
}

fn void test_symlink_relative_dir()
{
	Path target = temp_name("c3_symlink_rel_target");
	Path link = temp_name("c3_symlink_rel_link");

	path::mkdir(target)!!;
	defer (void)path::rmdir(target);

	if (!make_link(target.basename(), link)) return;
	defer remove_dir_link(link);

	assert(path::is_link(link));
	assert(path::is_dir(link));
	assert(path::treadlink(link)!! == target.basename());
}

fn void test_symlink_dangling()
{
	Path link = temp_name("c3_symlink_dangling");

	if (!make_link("does_not_exist", link)) return;
	defer (void)file::delete((String)link);

	assert(path::is_link(link));
	// PathFileExistsW does not follow links on Windows.
	if (!env::WIN32) assert(!path::exists(link));
	assert(path::treadlink(link)!! == "does_not_exist");
}

fn void test_symlink_target_not_normalized()
{
	Path link = temp_name("c3_symlink_raw");

	if (!make_link("sub/../x/./y", link)) return;
	defer (void)file::delete((String)link);

	assert(path::treadlink(link)!! == native_separators("sub/../x/./y"));
}

fn void test_symlink_long_target()
{
	Path link = temp_name("c3_symlink_long");
	DString target;
	defer target.free();
	for (int i = 0; i < 300; i++) target.append("d/");
	target.append("x");

	if (!make_link(target.str_view(), link)) return;
	defer (void)file::delete((String)link);

	String result = path::readlink(mem, link)!!;
	defer free(result);
	assert(result == native_separators(target.str_view()));
}

fn void test_symlink_missing_parent()
{
	Path link = temp_name("c3_symlink_missing_dir").tappend("link")!!;
	fault e = @catch(path::symlink("does_not_exist", link));
	if (env::WIN32 && e == io::NO_PERMISSION) return;
	assert(e == io::PARENT_DIR_MISSING);
}
