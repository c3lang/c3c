module file_stat_test @test @feat(POSIX);
import std::io, std::time;

fn void file_size_and_modified_time()
{
	String path = "unittest_file_stat.tmp";
	file::save(path, "1234567")!!;
	defer (void)file::delete(path);
	test::eq(file::get_size(path)!!, 7);
	assert(file::is_file(path) && !file::is_dir(path));
	double age = time::now().to_seconds() - os::native_get_modified_time(path)!!;
	assert(age > -5 && age < 3600, "modified %s s ago", age);
}
