// Currently disabled as they somewhat mess up the test output.
module std::os::process @test @feat(!EMSCRIPTEN) @feat(RUN_PROCESS_TESTS);

$featdef RUN_PROCESS_TESTS;

import std::os, std::io, std::net::os, std::time::clock, libc;

fn void test_inherit_stdio_stdout()
{
    // Test that with inherit_stdio, we can't capture stdout
    String[] command;
    $if env::WIN32:
        command = { "cmd.exe", "/c", "echo Hello with inherit_stdio" };
    $else
        command = { "echo", "Hello with inherit_stdio" };
    $endif
    
    Process process = process::spawn(command, INHERIT_STDIO)!!;
    defer process.destroy();
    
    // Join the process
    process.join()!!;
    
    // When using inherit_stdio, read_stdout should return 0 bytes
    char[100] buffer;
    sz bytes_read = process.read_stdout(&buffer[0], buffer.len)!!;
    assert(bytes_read == 0, "Expected 0 bytes when using inherit_stdio, got %d", bytes_read);
    
    // stdout() should return an empty file
    File stdout_file = process.stdout();
    assert(stdout_file.file == null, "Expected null file when using inherit_stdio");
}

fn void test_inherit_stdio_stderr()
{
    // Test that with inherit_stdio, stderr is also null
    String[] command;
    $if env::WIN32:
        command = { "cmd.exe", "/c", "echo Error >&2" };
    $else
        command = { "sh", "-c", "echo Error >&2" };
    $endif
    
    Process process = process::spawn(command, INHERIT_STDIO)!!;
    defer process.destroy();
    
    process.join()!!;
    
    // stderr() should return null file
    File stderr_file = process.stderr();
    assert(stderr_file.file == null, "Expected null file when using inherit_stdio");
    
    // read_stderr should return 0 bytes
    char[100] buffer;
    sz bytes_read = process.read_stderr(&buffer[0], buffer.len)!!;
    assert(bytes_read == 0, "Expected 0 bytes when reading stderr with inherit_stdio");
}

fn void test_inherit_stdio_comparison()
{
    // Compare behavior with and without inherit_stdio
    String[] command;
    $if env::WIN32:
        command = { "cmd.exe", "/c", "echo Test output" };
    $else
        command = { "echo", "Test output" };
    $endif
    
    // First without inherit_stdio
    Process process1 = process::spawn(command)!!;
    defer process1.destroy();
    
    process1.join()!!;
    
    char[100] buffer1;
    sz bytes_read1 = process1.read_stdout(&buffer1[0], buffer1.len)!!;
    assert(bytes_read1 > 0, "Expected output without inherit_stdio");
    
    // Now with inherit_stdio
    Process process2 = process::spawn(command, INHERIT_STDIO)!!;
    defer process2.destroy();
    
    process2.join()!!;
    
    char[100] buffer2;
    sz bytes_read2 = process2.read_stdout(&buffer2[0], buffer2.len)!!;
    assert(bytes_read2 == 0, "Expected no output with inherit_stdio");
}

fn void test_inherit_stdio_exit_code()
{
    // Test that processes complete successfully with inherit_stdio
    String[] command;
    $if env::WIN32:
        command = { "cmd.exe", "/c", "exit 0" };
    $else
        command = { "true" };
    $endif
    
    Process process = process::spawn(command, INHERIT_STDIO)!!;
    defer process.destroy();
    
    CInt exit_code = process.join()!!;
    assert(exit_code == 0, "Process should exit with code 0, got %d", exit_code);
    
    // Verify process is not running after join
    assert(!process.is_alive, "Process should not be running after join");
}

fn void test_inherit_stdio_redirect() 
{
    // This test verifies that stdio inheritance doesn't crash and works with the OS
    String[] command;
    
    $if env::WIN32:
        // Create a test command that will write to stdout
        command = { "cmd.exe", "/c", "echo Test output from child process with inherit_stdio" };
    $else
        // For POSIX systems
        command = { "echo", "Test output from child process with inherit_stdio" };
    $endif
    
    // Create a subprocess that inherits stdio
    Process process = process::spawn(command, INHERIT_STDIO)!!;
    defer process.destroy();
    
    // Wait for process to complete
    CInt exit_code = process.join()!!;
    
    // Since inherit_stdio is enabled, verify:
    // 1. Process completed successfully
    // 2. We can't read from its stdout/stderr (as expected)
    assert(exit_code == 0, "Process should complete successfully");
    assert(process.stdout().file == null, "stdout should be null with inherit_stdio");
    assert(process.stderr().file == null, "stderr should be null with inherit_stdio");
    
    char[100] buffer;
    sz stdout_bytes = process.read_stdout(&buffer[0], buffer.len)!!;
    sz stderr_bytes = process.read_stderr(&buffer[0], buffer.len)!!;
    
    assert(stdout_bytes == 0, "Should read 0 bytes from stdout");
    assert(stderr_bytes == 0, "Should read 0 bytes from stderr");
}

fn void test_run_capture_stdout_no_trailing_newline() @test @feat(POSIX)
{
	char[64] buffer;
	String result = process::run_capture_stdout(&buffer, {"printf", "hello"})!!;
	assert(result == "hello", "got '%s'", result);
}

fn void test_run_capture_stdout_strips_trailing_newline() @test @feat(POSIX)
{
	char[64] buffer;
	String result = process::run_capture_stdout(&buffer, {"echo", "hello"})!!;
	assert(result == "hello\n", "got '%s'", result);
}

fn void test_run_capture_stdout_larger_than_pipe() @test @feat(POSIX)
{
	char[16] buffer;
	test::eq(process::run_capture_stdout(&buffer, {"head", "-c", "150000", "/dev/zero"})!!.len, 16);
}

fn void test_run_capture_stdout_exit_code() @test @feat(POSIX)
{
	char[16] buffer;
	int exit_code;
	test::eq(process::run_capture_stdout(&buffer, {"sh", "-c", "echo hi; exit 3"}, exit_code: &exit_code)!!, "hi\n");
	test::eq(exit_code, 3);
}

fn void test_discard() @test @feat(POSIX)
{
	String[] command = {"sh", "-c", "head -c 150000 /dev/zero >&2; echo hi; cat; exit 3"};
	char[16] buffer;
	test::eq(process::run_capture_stdout(&buffer, command)!!, "hi\n");
	test::eq(process::run(command, in: DISCARD, out: DISCARD, err: DISCARD)!!, 3);
}

fn void test_capture_and_discard_win32() @test @feat(WIN32)
{
	// 150000 bytes on stdout and on stderr, more than the pipe holds.
	String[] out = {"cmd.exe", "/c", "for /L %i in (1,1,15000) do @echo 12345678"};
	String[] err = {"cmd.exe", "/c", "(for /L %i in (1,1,15000) do @echo 12345678 1>&2) & echo hi& findstr x & exit 3"};
	char[16] buffer;
	int exit_code;
	test::eq(process::run_capture_stdout(&buffer, out, INHERIT_ENV)!!.len, 16);
	test::eq(process::run_capture_stdout(&buffer, err, INHERIT_ENV, exit_code: &exit_code)!!, "hi\r\n");
	test::eq(exit_code, 3);
	test::eq(process::run(out, INHERIT_ENV, in: process::DISCARD, out: process::DISCARD, err: process::DISCARD)!!, 0);
}

fn void test_pipe_cloexec_leak() @test @feat(POSIX)
{
	// Process A reads from stdin and exits when its stdin pipe closes
	Process a = process::spawn({"cat"})!!;

	// Process B is a long running process that shouldn't interfere with A
	Process b = process::spawn({"sleep", "2"})!!;

	// We close the parent's handle to A's stdin.
	// If FD_CLOEXEC was missing on A's pipe, B would have inherited a write-handle to A's stdin.
	// A would stay alive waiting for B to exit, even though the parent closed it.
	libc::fclose(a.stdin_file);
	a.stdin_file = null;

	Clock start = clock::now();
	a.join()!!; // Join A, waiting for it to exit

	long ms = start.to_now().to_ms();

	a.destroy();

	b.terminate()!!;
	b.join()!!;
	b.destroy();

	// If missing FD_CLOEXEC, A's join would take >= 2000 milliseconds
	// Since it's fixed, it should return near instantly (< 1000 ms)
	assert(ms < 1000, "Process A hung waiting for Process B to close its leaked stdin fd!");
}

fn void test_write_to_stdin() @test {
$if env::WIN32:
	Process? subprocess = process::spawn({`powershell`, `-C`, `Read-Host`}, INHERIT_ENV);
$else
	Process? subprocess = process::spawn({"tee"}, ASYNC_OUTPUT);
$endif
	test::eq(@ok(subprocess), true);
	sz? write = subprocess!!.write_stdin(")");
	test::eq(@ok(write), true);
	test::eq(write!!, 1);
	char buf;
	test::eq(@ok(subprocess!!.join()), true);
	sz? read = subprocess!!.read_stdout(&buf, 1);
	test::eq(@ok(read), true);
	test::eq(read!!, 1);
	test::eq(buf, ')');
}

fn void test_partial_inherit_stdin() @test
{
	// Test partial inherit — inherit stdin, capture stdout/stderr
	String[] command;
	$if env::WIN32:
		command = { "cmd.exe", "/c", "echo Hello" };
	$else
		command = { "echo", "Hello" };
	$endif
	
	Process process = process::spawn(command, in: process::INHERIT)!!;
	defer process.destroy();
	
	process.join()!!;
	
	// stdin_file should be null
	assert(process.stdin_file == null, "Expected null file when using inherit");

	char[64] buffer;
	sz bytes = process.read_stdout(&buffer[0], buffer.len)!!;
	assert(bytes > 0, "Expected captured stdout with inherited stdin");
}

fn void test_pipe_bind_stdout_to_stdin() @test @feat(POSIX)
{
	// Test pipe binding between two processes (A | B)
	CInt[2] pipe;

	const int F_SETFD = 2;
	const int FD_CLOEXEC = 1;
	assert(!posix::pipe(&pipe));
	os::fcntl((NativeSocket)pipe[0], F_SETFD, FD_CLOEXEC);
	os::fcntl((NativeSocket)pipe[1], F_SETFD, FD_CLOEXEC);

	// ls | grep
	Process a = process::spawn({"ls"}, out: bind(pipe[1]))!!;

	Process b = process::spawn({"grep", "."}, in: bind(pipe[0]), out: process::CAPTURE)!!;

	libc::close(pipe[0]);
	libc::close(pipe[1]);

	a.join()!!;
	b.join()!!;

	char[64] buf;
	sz bytes = b.read_stdout(&buf[0], buf.len)!!;
	assert(bytes > 0, "Expected output from piped grep");

	a.destroy();
	b.destroy();
}

fn void test_pipe_bind_stdout_to_stdin() @test @feat(WIN32)
{
    // Test pipe binding between two processes (A | B) on Windows
	Win32_SECURITY_ATTRIBUTES sa = { Win32_SECURITY_ATTRIBUTES::size, null, 1 };
	Win32_HANDLE rd, wr;
	win32::createPipe(&rd, &wr, &sa, 0);
	win32::setHandleInformation(rd, win32::HANDLE_FLAG_INHERIT, 0);

	Process a = process::spawn({"cmd.exe", "/c", "echo Hello"}, out: bind(wr))!!;
	win32::closeHandle(wr);
	win32::setHandleInformation(rd, win32::HANDLE_FLAG_INHERIT, 1);

	Process b = process::spawn({"cmd.exe", "/c", "findstr .*"}, INHERIT_ENV, in: bind(rd))!!;

	win32::closeHandle(rd);

	a.join()!!;
	b.join()!!;

	char[64] buf;
	sz bytes = b.read_stdout(&buf[0], buf.len)!!;
	assert(bytes > 0, "Expected output from piped findstr");
	test::eq((String)buf[:7] , "Hello\r\n");

	a.destroy();
	b.destroy();
}

fn void test_spawn_invalid_utf8_argument() @test @feat(WIN32)
{
	String bad = (String)(char[]){ 'a', 0xFF, 'b' };
	test::@error(process::spawn({ "cmd.exe", "/c", "rem", bad }), string::INVALID_UTF8);
}

fn void test_spawn_command_line_too_long() @test @feat(WIN32)
{
	// "cmd.exe /c rem " is 15 characters, the limit is 32766 characters.
	DString arg = dstring::temp();
	arg.append_char_repeat('x', 32766 - 15 + 1);
	test::@error(process::spawn({ "cmd.exe", "/c", "rem", arg.str_view() }), process::COMMAND_LINE_TOO_LONG);
}

fn void test_spawn_command_line_at_limit() @test @feat(WIN32)
{
	DString arg = dstring::temp();
	arg.append_char_repeat('x', 32766 - 15);
	Process process = process::spawn({ "cmd.exe", "/c", "rem", arg.str_view() })!!;
	defer process.destroy();
	process.join()!!;
}

fn void test_spawn_command_line_too_long_after_quoting() @test @feat(WIN32)
{
	// 16383 quotes need a backslash each, plus surrounding quotes: 15 + 2 * 16383 + 2 > 32766.
	DString arg = dstring::temp();
	arg.append_char_repeat('"', 16383);
	test::@error(process::spawn({ "cmd.exe", "/c", "rem", arg.str_view() }), process::COMMAND_LINE_TOO_LONG);
}

fn void test_spawn_failure_fd_leak() @feat(POSIX)
{
	int leaked;
	for (int fd = 0; fd < 1024; fd++) if (os::fcntl((NativeSocket)fd, os::F_GETFD) != -1) leaked--;

	for (int i = 0; i < 10; i++)
	{
		$if env::ANDROID:
			// Bionic's posix_spawn doesn't report exec failures to the parent,
			// so fail while setting up stderr instead.
			test::@error(process::spawn({ "sh" }, err: process::bind(-1)), process::FAILED_TO_BIND_STDERR);
		$else
			test::@error(process::spawn({ "fake_command" }), process::FAILED_TO_START_PROCESS);
		$endif
	}

	for (int fd = 0; fd < 1024; fd++) if (os::fcntl((NativeSocket)fd, os::F_GETFD) != -1) leaked++;
	test::eq(leaked, 0);
}

fn void test_process_terminate_after_join()
{
	String[] command;
	$if env::WIN32:
		command = { "cmd.exe", "/c", "exit 0" };
	$else
		command = { "sh" };
	$endif
	Process ps = process::spawn(command)!!;
	defer (void)ps.destroy();
	ps.join()!!;
	ps.terminate()!!;
}

fn void test_process_is_running_keeps_exit_code() @feat(POSIX)
{
	Process ps = process::spawn({ "sh" })!!;
	defer (void)ps.destroy();
	test::eq(ps.is_running()!!, true);
	ps.write_stdin("exit 42\n")!!;
	while (ps.is_running()!!);
	test::eq(ps.join()!!, 42);
}

fn void test_process_is_running_after_terminate() @feat(POSIX)
{
	Process ps = process::spawn({ "sh" })!!;
	defer (void)ps.destroy();
	test::eq(ps.is_running()!!, true);
	ps.terminate()!!;
	while (ps.is_running()!!);
	test::eq(ps.join()!!, libc::EXIT_FAILURE);
}
