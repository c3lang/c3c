module file_errors_test @test @feat(LINUX);
import std::io;

fn void save_reports_close_failure()
{
	test::@error(file::save("/dev/full", "bytes that fit in the stdio buffer, so the error comes from the fclose call"), io::OUT_OF_SPACE);
}

fn void write_reports_partial_failure()
{
	File f = file::open("/dev/full", "w")!!;
	defer (void)f.close();
	char[100] small;
	// Leave bytes in the stdio buffer, so the next fwrite is partial, not 0.
	test::eq(f.write(&small)!!, 100);
	char[16384] big;
	test::@error(f.write(&big), io::OUT_OF_SPACE);
}

fn void flush_reports_failure()
{
	File f = file::open("/dev/full", "w")!!;
	defer (void)f.close();
	test::eq(f.write("stays in the stdio buffer")!!, 25);
	test::@error(f.flush(), io::OUT_OF_SPACE);
}
