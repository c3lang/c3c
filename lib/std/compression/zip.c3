<*
 ZIP archive module (STORE and DEFLATE).

 API:
 - fn ZipArchive? open(Allocator allocator, String path, String mode = "r")
 - fn ZipArchive? recover(Allocator allocator, String path, )
 - fn void?       ZipArchive.extract(&self, String output_dir)
 - fn ZipEntry?   ZipArchive.stat(&self, String filename)
 - fn char[]?     ZipArchive.read_file_all(&self, Allocator allocator, String filename)
 - fn void?       ZipArchive.close(&self)
*>
module std::compression::zip;
import std::io, std::collections::list, std::hash::crc32, std::time, std::math;
import std::encoding::codepage, std::compression::deflate;
import std::crypto::aes, std::hash::sha1, std::sort;
import libc;

excuse
{
	INVALID_ARGUMENT,
	IO_ERROR,
	CORRUPTED_DATA,
	ENTRY_NOT_FOUND,
	ENCRYPTED_FILE,
	PASSWORD_NEEDED,
	PASSWORD_MISMATCH,
	UNSUPPORTED_METHOD,
	INVALID_PATH,
	OVERLAPPING_ENTRIES
}
<*
 Describes a single entry within a ZIP archive.
*>
struct ZipEntry
{
	String name;
	long uncompressed_size;
	long compressed_size;
	bool is_directory;
	bool is_encrypted;
	uint crc32;
	long offset;
	ZipMethod method;
	ushort last_mod_time;
	ushort last_mod_date;
}

fn Time ZipEntry.time(&self) => dos_date_time_to_time(self.last_mod_date, self.last_mod_time);

alias ZipEntryList = List{ZipEntry};

struct ZipArchive
{
	File* file;
	Allocator allocator;
	ZipEntryList entries;
	String mode;
	String path;
	String comment;
}

constset ZipMethod : UShortLE
{
	STORE = {0},
	DEFLATE = {8},
	AEX = {99},
}

<*
 Opens a ZIP archive.
 @param allocator : `The allocator to use.`
 @param path : `The path to the ZIP file.`
 @param mode : `Opening mode ("r", "w", "w+").`
 @return `The opened archive.`
 @require mode == "r" || mode == "w" || mode == "w+"
*>
fn ZipArchive? open(Allocator allocator, String path, String mode = "r")
{
	if (mode == "w" || mode == "w+")
	{
		File f = file::open(path, mode == "w+" ? "w+" : "w+b")!;

		ZipArchive archive;
		archive.allocator = allocator;
		archive.file = alloc::new(allocator, File, f);
		archive.entries.init(allocator);
		archive.path = path.copy(allocator);
		archive.mode = mode.copy(allocator);
		return archive;
	}
	if (mode != "r") return INVALID_ARGUMENT~;

	File f = file::open(path, "rb")!;
	// The handle belongs to the archive once it has been created, and archive.close() closes it.
	bool owned = false;
	defer catch
	{
		if (!owned) (void)f.close();
	}

	long file_size = f.size()!;
	if (file_size < ZipEOCD::size) return CORRUPTED_DATA~;

	ZipEOCD eocd;
	long eocd_pos;
	if (!_find_eocd(&f, file_size, &eocd, &eocd_pos)!) return CORRUPTED_DATA~;

	ZipArchive archive;
	archive.allocator = allocator;
	archive.file = alloc::new(allocator, File, f);
	archive.entries.init(allocator);
	archive.path = path.copy(allocator);
	archive.mode = mode.copy(allocator);
	owned = true;
	defer catch (void)archive.close();

	if (eocd.comment_len.val)
	{
		char[] comment_data = alloc::alloc_array(allocator, char, (sz)eocd.comment_len.val);
		defer alloc::free(allocator, comment_data);
		archive.file.seek(eocd_pos + ZipEOCD::size)!;
		if (io::read_buffer(archive.file, comment_data)! == (sz)eocd.comment_len.val)
		{
			archive.comment = codepage::decode(allocator, comment_data, CP437)!;
		}
	}

	long cd_offset = eocd.cd_offset.val;
	long num_entries = eocd.num_entries.val;

	// ZIP64: the 32 bit fields are saturated, the real values are in the ZIP64 end record.
	bool needs_zip64 = eocd.num_entries.val == 0xFFFF || eocd.cd_offset.val == 0xFFFFFFFF || eocd.cd_size.val == 0xFFFFFFFF;
	if (needs_zip64)
	{
		bool found = _read_zip64_cd(archive.file, eocd_pos, &cd_offset, &num_entries)!;
		// 0xFFFF entries and 0xFFFFFFFF sized fields are valid values without a ZIP64 record, except for the offset.
		if (!found && eocd.cd_offset.val == 0xFFFFFFFF) return CORRUPTED_DATA~;
	}

	// Every central directory header takes at least ZipCDH::size bytes.
	if (cd_offset < 0 || cd_offset > eocd_pos || num_entries < 0 || num_entries > (eocd_pos - cd_offset) / ZipCDH::size) return CORRUPTED_DATA~;
	archive.file.seek(cd_offset)!;

	for (long i = 0; i < num_entries; i++)
	{
		archive.entries.push(_parse_zip_cd_entry(archive.file, allocator))!;
	}

	return archive;
}

<*
 Recovers a ZIP archive by scanning for Local File Headers
 when the Central Directory is missing or corrupted.
 @param allocator : `The allocator to use.`
 @param path : `The path to the broken ZIP file.`
 @return `The recovered archive.`
*>
fn ZipArchive? recover(Allocator allocator, String path)
{
	File f = file::open(path, "rb")!;
	bool owned = false;
	defer catch if (!owned) (void)f.close();

	ZipArchive archive = {
		.allocator = allocator,
		.file = alloc::new(allocator, File, f),
		.path = path.copy(allocator),
		.mode = "r".copy(allocator)
	};
	archive.entries.init(allocator);
	owned = true;
	defer catch (void)archive.close();

	char[4] sig_buf;
	while (true)
	{
		long offset = archive.file.cursor()!;
		if (io::read_buffer(archive.file, &sig_buf)! < 4) break;

		if (bitorder::read(sig_buf, UIntLE) != ZIP_LFH_SIG)
		{
			archive.file.seek(-3, FROM_CURSOR)!;
			continue;
		}

		ZipLFH lfh;
		if (io::read_buffer(archive.file, ((char*)&lfh.version_needed)[:ZipLFH::size - 4])! != ZipLFH::size - 4) break;
		lfh.signature.val = ZIP_LFH_SIG;

		char[] raw_name = alloc::alloc_array(allocator, char, lfh.filename_len.val);
		if (raw_name && io::read_buffer(archive.file, raw_name)! != raw_name.len)
		{
			alloc::free(allocator, raw_name);
			break;
		}

		String name = _decode_filename(allocator, raw_name, (lfh.flags.val & 0x0800) != 0)!;

		long uncompressed_size = lfh.uncompressed_size.val;
		long compressed_size = lfh.compressed_size.val;
		if (lfh.extra_field_len.val > 0 && (uncompressed_size == 0xFFFFFFFF || compressed_size == 0xFFFFFFFF))
		{
			// ZIP64 local header: the real sizes are in the extra field.
			char[] extra_field = alloc::alloc_array(allocator, char, lfh.extra_field_len.val);
			defer alloc::free(allocator, extra_field);
			if (io::read_buffer(archive.file, extra_field)! != extra_field.len)
			{
				alloc::free(allocator, name);
				break;
			}
			ZipCDH sentinel = { .uncompressed_size.val = 0xFFFFFFFF, .compressed_size.val = 0xFFFFFFFF };
			long ignored_offset;
			if (catch _parse_zip64_extra(extra_field, &sentinel, &uncompressed_size, &compressed_size, &ignored_offset))
			{
				alloc::free(allocator, name);
				break;
			}
		}
		else
		{
			archive.file.seek(lfh.extra_field_len.val, FROM_CURSOR)!;
		}

		if (uncompressed_size < 0 || compressed_size < 0)
		{
			alloc::free(allocator, name);
			break;
		}
		ZipEntry entry = {
			.name = name,
			.compressed_size = compressed_size,
			.uncompressed_size = uncompressed_size,
			.crc32 = lfh.crc32.val,
			.offset = offset,
			.method = lfh.method,
			.last_mod_time = lfh.last_mod_time.val,
			.last_mod_date = lfh.last_mod_date.val,
			.is_directory = name.ends_with("/") || name.ends_with("\\"),
			.is_encrypted = (lfh.flags.val & 1) != 0
		};

		archive.entries.push(entry);

		archive.file.seek(compressed_size, FROM_CURSOR)!;
	}

	if (archive.entries.len() == 0) return CORRUPTED_DATA~;
	return archive;
}

<*
 Closes the ZIP archive, writing the central directory if in write mode.
*>
fn void? ZipArchive.close(&self)
{
	defer {
		(void)self.file.close();

		foreach (&entry : self.entries)
		{
			alloc::free(self.allocator, entry.name);
		}
		self.entries.free();
		alloc::free(self.allocator, self.mode);
		alloc::free(self.allocator, self.path);
		if (self.comment.len > 0) alloc::free(self.allocator, self.comment);
		if (self.file) alloc::free(self.allocator, self.file);
	}

	if (self.mode.starts_with("w"))
	{
		self.file.flush()!;
		long cd_offset = self.file.cursor()!;
		long cd_size = 0;

		for (sz i = 0; i < self.entries.len(); i++)
		{
			_write_cd_entry(self.file, self.allocator, self.entries.get_ref(i), &cd_size)!;
		}

		_write_eocd_records(self.file, self.allocator, self.entries.len(), cd_size, cd_offset, self.comment)!;
	}
}

<*
 Extracts the entire archive to the specified directory.
 Like unzip, it stops with OVERLAPPING_ENTRIES when an entry reuses data of another entry.
 @param output_dir : `The directory to extract to.`
 @param password : `The password if a file is encrypted.`
*>
fn void? ZipArchive.extract(&self, String output_dir, String password = "") => @pool()
{
	Path dir = path::tnew(output_dir)!;
	List{ZipSpan} read_spans;
	for (sz i = 0; i < self.count(); i++)
	{
		ZipEntry entry = self.stat_at(i) ?? ENTRY_NOT_FOUND~!;

		// Check for Zip Slip attack
		if (entry.name.starts_with("/") || entry.name.starts_with("\\")) return INVALID_PATH~;
		if (entry.name.len >= 2 && entry.name[1] == ':') return INVALID_PATH~;

		Path out_file = dir.tappend(entry.name) ?? INVALID_PATH~!;

		// Zip Slip check 2: Should start with the path
		if (!out_file.starts_with(dir)) return INVALID_PATH~;
		// Should end with a separator directly after.
		if (out_file.len > dir.len && !path::is_separator(out_file[dir.len]))  return INVALID_PATH~;

		if (entry.is_directory)
		{
			(void)path::mkdir(out_file, true);
			continue;
		}
		if (try parent = out_file.parent()) (void)path::mkdir(parent, true);

		ZipEntryReader reader = self.open_reader(entry.name, password)!;
		defer (void)reader.close();
		long data_start = reader.adapter.start_offset;
		// Like unzip, refuse entries that start inside data that was already extracted (overlapping entries zip bomb).
		sz index = sort::binarysearch(&read_spans, (ZipSpan){ data_start, data_start }, fn int(ZipSpan s, ZipSpan pos) => s.y <= pos.x ? -1 : (int)(s.x > pos.x));
		long next_start = index < read_spans.len() ? read_spans[index].x : long::max;
		if (next_start <= data_start) return OVERLAPPING_ENTRIES~;

		File f = file::open(out_file, "wb")!;
		bool closed = false;
		defer
		{
			if (!closed) (void)f.close();
		}
		char[65536] buffer;
		Crc32 crc;
		crc.init();
		while (sz n = reader.read(&buffer)!)
		{
			crc.update(buffer[:n]);
			if (f.write(buffer[:n])! != n) return IO_ERROR~;
		}
		long data_end = data_start + reader.adapter.pos;
		if (reader.inflater) data_end -= reader.inflater.copy_unused_input(&buffer);
		// The whole ciphertext of an AE entry is read to check its HMAC.
		if (reader.adapter.aex) data_end = data_start + reader.adapter.size;
		if (next_start < data_end) return OVERLAPPING_ENTRIES~;
		read_spans.insert_at(index, { data_start, data_end });
		// Close before setting the time, flushing the buffered data would change it again.
		closed = true;
		f.close()!;

		// AE-2 entries carry no CRC.
		if (reader.adapter.aex != 2 && ~crc.result != entry.crc32)
		{
			(void)file::delete(out_file);
			return CORRUPTED_DATA~;
		}
		// Not being able to restore the time is not worth failing the extraction.
		(void)file::set_modified_time(out_file, (Time_t)entry.time().to_seconds());
	}

	// Set directory timestamps (reverse order for subdirectories)
	for (sz i = self.count(); i > 0; i--)
	{
		ZipEntry? entry = self.stat_at(i - 1);
		if (catch entry) continue;
		if (!entry.is_directory) continue;
		if (try out_file = dir.tappend(entry.name))
		{
			(void)file::set_modified_time(out_file, (Time_t)entry.time().to_seconds());
		}
	}
}

fn sz ZipArchive.count(&self) => self.entries.len();

<*
 Returns metadata for the entry at the given index.
 @require index < self.count()
*>
fn ZipEntry? ZipArchive.stat_at(&self, sz index)
{
	if (index >= self.entries.len()) return ENTRY_NOT_FOUND~;
	return self.entries.get(index);
}

<*
 Returns metadata for the entry with the given filename.
*>
fn ZipEntry? ZipArchive.stat(&self, String filename)
{
	foreach (&entry : self.entries)
	{
		if (entry.name == filename) return *entry;
	}
	return ENTRY_NOT_FOUND~;
}


<*
 Reads an entire file from the archive.
 @param allocator : `The allocator to use.`
 @param filename : `The name of the file to read.`
 @param password : `The password if file is encrypted.`
 @return `The uncompressed file data.`
*>
fn char[]? ZipArchive.read_file_all(&self, Allocator allocator, String filename, String password = "")
{
	ZipEntryReader reader = self.open_reader(filename, password)!;
	defer (void)reader.close();
	ZipEntry entry = self.stat(filename)!;

	char[] data;
	defer catch if (data.ptr) alloc::free(allocator, data);

	data = io::read_fully(allocator, &reader)!;

	if (reader.adapter.aex == 2) return data;

	Crc32 crc;
	crc.init();
	crc.update(data);
	if (~crc.result != entry.crc32) return CORRUPTED_DATA~;

	return data;
}


<*
 Adds a directory entry to the archive.
*>
fn void? ZipArchive.add_directory(&self, String dirname)
{
	String dir_name = dirname;
	if (!dirname.ends_with("/"))
	{
		dir_name = string::tformat("%s/", dirname);
	}

	ZipEntryWriter? writer_opt = self.open_writer(dir_name, STORE);
	if (catch err = writer_opt) return err~;

	ZipEntryWriter writer = writer_opt;
	writer.entry.is_directory = true;
	writer.close()!;
}

<*
 Writes an entire file to the archive.
 @param filename : `The name of the file to create.`
 @param data : `The data to write.`
 @param method : `Compression method.`
 @param level : `Deflate level, deflate::MIN_LEVEL (fastest) to deflate::MAX_LEVEL (smallest). Ignored for STORE.`
 @require method != DEFLATE || (level >= deflate::MIN_LEVEL && level <= deflate::MAX_LEVEL)
*>
fn void? ZipArchive.write_file(&self, String filename, char[] data, ZipMethod method = DEFLATE, int level = deflate::DEFAULT_LEVEL)
{
	ZipEntryWriter writer = self.open_writer(filename, method, level)!;

	writer.write(data)!;
	writer.close()!;
}

struct ZipEntryReader (InStream)
{
	long size; // Uncompressed size
	long pos;  // Uncompressed position
	ZipMethod method;
	// For DEFLATE
	Inflater* inflater;
	ArchiveStreamAdapter adapter;
	char* bit_buf;
}

fn sz? ZipEntryReader.read(&self, char[] buffer) @dynamic
{
	if (self.method == STORE)
	{
		sz n = self.adapter.read(buffer)!;
		self.pos += n;
		return n;
	}
	else if (self.method == DEFLATE)
	{
		if (self.inflater == null)
		{
			self.inflater = alloc::new(self.adapter.archive.allocator, Inflater);
			self.bit_buf = alloc::alloc_array(self.adapter.archive.allocator, char, 8192);
			self.inflater.init(&self.adapter, self.bit_buf[:8192]);
		}

		sz n = self.inflater.read(buffer)!;
		self.pos += n;
		return n;
	}

	return UNSUPPORTED_METHOD~;
}

fn void? ZipEntryReader.close(&self) @dynamic
{
	if (self.method == DEFLATE && self.inflater != null)
	{
		alloc::free(self.adapter.archive.allocator, self.bit_buf);
		alloc::free(self.adapter.archive.allocator, self.inflater);
		self.inflater = null;
		self.bit_buf = null;
	}
	return;
}

fn char? ZipEntryReader.read_byte(&self) @dynamic
{
	return io::read_byte_using_read(self);
}

fn long ZipEntryReader.len(&self) @dynamic
{
	return self.size;
}

fn long? ZipEntryReader.available(&self) @dynamic
{
	return self.size - self.pos;
}

fn long? ZipEntryReader.cursor(&self) @dynamic
{
	return self.pos;
}

fn void? ZipEntryReader.seek(&self, long offset, SeekOrigin seek = FROM_START) @dynamic
{
	// Deflated data cannot be seeked and the AES counter cannot be repositioned.
	if (self.method == DEFLATE || self.adapter.aex) return io::UNSUPPORTED_OPERATION~;

	long new_pos = self.pos;
	switch (seek)
	{
		case FROM_START:
			if (offset < 0) return io::INVALID_ARGUMENT~;
			new_pos = offset;
		case FROM_CURSOR:
			new_pos = new_pos + offset;
		case FROM_END:
			new_pos = self.size + offset;
	}
	if (new_pos < 0) return io::INVALID_ARGUMENT~;
	if (new_pos > self.size) new_pos = self.size;
	self.pos = new_pos;
	self.adapter.pos = new_pos;
}

<*
 Opens a reader for an entry.
 @param filename : `The name of the file to read.`
 @param password : `The password if file is encrypted.`
 @return `A reader for the entry's data.`
*>
fn ZipEntryReader? ZipArchive.open_reader(&self, String filename, String password = "")
{
	ZipEntry? entry = self.stat(filename);
	if (catch entry) return ENTRY_NOT_FOUND~;


	self.file.flush()!;
	self.file.seek(entry.offset)!;
	ZipLFH lfh;
	if (catch io::read_any(self.file, &lfh)) return CORRUPTED_DATA~;
	if (lfh.signature.val != ZIP_LFH_SIG) return CORRUPTED_DATA~;

	ZipEntryReader reader;

	reader.adapter.archive = self;
	long start_offset = entry.offset + ZipLFH::size + lfh.filename_len.val + lfh.extra_field_len.val;
	reader.adapter.start_offset = start_offset;
	reader.adapter.size = entry.compressed_size;
	reader.size = entry.uncompressed_size;
	reader.method = entry.method;

	// AE-X decryption.
	if (entry.is_encrypted)
	{
		_init_aex_reader(self.file, &entry, &lfh, password, &reader)!;
	}
	// Like unzip, trust the compressed size of a STORE entry over its uncompressed size.
	if (reader.method == STORE) reader.size = reader.adapter.size;

	return reader;
}

struct ZipEntryWriter (OutStream)
{
	ZipArchive* archive;
	ZipEntry entry;
	Crc32 crc;
	ZipLFH lfh;
	long lfh_offset;
	Deflater deflater;
	bool use_deflater;
}

fn sz? ZipEntryWriter.write(&self, char[] bytes) @dynamic
{
	if (bytes.len == 0) return 0;

	self.crc.update(bytes);
	self.entry.uncompressed_size += bytes.len;

	if (self.entry.method == STORE)
	{
		sz n = self.archive.file.write(bytes)!;
		self.entry.compressed_size += n;
		return n;
	}
	else
	{
		return self.deflater.write(bytes);
	}
}

fn void? ZipEntryWriter.write_byte(&self, char c) @dynamic
{
	char[1] b = { c };
	self.write(&b)!;
}

fn void? ZipEntryWriter.close(&self) @dynamic
{
	if (self.entry.method == DEFLATE)
	{
		self.deflater.close()!;
		self.entry.compressed_size = self.deflater.total_out;
	}

	self.entry.crc32 = ~self.crc.result;

	self.lfh.crc32.val = self.entry.crc32;

	// ZIP64 sentinel: readers typically fallback to Central Directory for actual sizes.
	self.lfh.compressed_size.val = (uint)math::min(self.entry.compressed_size, (long)0xFFFFFFFF);
	self.lfh.uncompressed_size.val = (uint)math::min(self.entry.uncompressed_size, (long)0xFFFFFFFF);

	long end_pos = self.archive.file.cursor()!;

	self.archive.file.seek(self.lfh_offset)!;
	io::write_any(self.archive.file, &self.lfh)!;

	self.archive.file.seek(end_pos)!;

	self.archive.entries.push(self.entry);
}

<*
 Opens a writer for a new entry.
 @param filename : `The name of the file to create in the archive.`
 @param method : `Compression method.`
 @param level : `Deflate level, deflate::MIN_LEVEL (fastest) to deflate::MAX_LEVEL (smallest). Ignored for STORE.`
 @return `A writer for the new entry.`
 @require method != DEFLATE || (level >= deflate::MIN_LEVEL && level <= deflate::MAX_LEVEL)
*>
fn ZipEntryWriter? ZipArchive.open_writer(&self, String filename, ZipMethod method = DEFLATE, int level = deflate::DEFAULT_LEVEL)
{
	if (!self.mode.starts_with("w")) return IO_ERROR~;

	ZipEntryWriter writer;
	writer.archive = self;
	writer.entry.name = filename.copy(self.allocator);
	defer catch alloc::free(self.allocator, writer.entry.name);

	writer.entry.method = method;
	writer.entry.offset = self.file.cursor()!;
	writer.crc.init();
	writer.lfh_offset = writer.entry.offset;

	writer.lfh = {
		.signature.val = ZIP_LFH_SIG,
		.version_needed.val = 20,
		.method = method,
		.flags.val = 0x0800, // UTF-8 flag
		.filename_len.val = (ushort)filename.len,
	};

	Time now = time::now();
	writer.entry.last_mod_time = time_to_dos_time(now);
	writer.entry.last_mod_date = time_to_dos_date(now);
	writer.lfh.last_mod_time.val = writer.entry.last_mod_time;
	writer.lfh.last_mod_date.val = writer.entry.last_mod_date;

	io::write_any(self.file, &writer.lfh)!;
	self.file.write(filename)!;

	if (method == DEFLATE)
	{
		writer.deflater.init(self.allocator, self.file, level);
		writer.use_deflater = true;
	}

	return writer;
}

// -----------------------------------------------------------------------------
// PRIVATE IMPLEMENTATION
// -----------------------------------------------------------------------------

struct ArchiveStreamAdapter (InStream) @private
{
	ZipArchive* archive;
	long start_offset;
	long size;
	long pos;

	// For AEX decryption
	ushort aex; // 0: unencrypted, 1: AE-1, 2: AE-2
	Aes aes;
}

fn sz? ArchiveStreamAdapter.read(&self, char[] buffer) @dynamic
{
	if (self.pos >= self.size || !buffer.len) return 0;

	sz to_read = (sz)math::min((long)buffer.len, self.size - self.pos);

	long abs_pos = self.start_offset + self.pos;

	// Note: ZipArchive shared file handle access is not thread-safe.
	self.archive.file.seek(abs_pos)!;
	sz n = io::read_buffer(self.archive.file, buffer[:to_read])!;
	if (self.aex) self.aes.decrypt_buffer(buffer[:n], buffer[:n]);
	self.pos += n;
	return n;
}

fn char? ArchiveStreamAdapter.read_byte(&self) @dynamic
{
	return io::read_byte_using_read(self);
}

struct ZipLFH @packed @private
{
	UIntLE signature;
	UShortLE version_needed;
	UShortLE flags;
	ZipMethod method;
	UShortLE last_mod_time;
	UShortLE last_mod_date;
	UIntLE crc32;
	UIntLE compressed_size;
	UIntLE uncompressed_size;
	UShortLE filename_len;
	UShortLE extra_field_len;
}

struct ZipCDH @packed @private
{
	UIntLE signature;
	UShortLE version_made_by;
	UShortLE version_needed;
	UShortLE flags;
	ZipMethod method;
	UShortLE last_mod_time;
	UShortLE last_mod_date;
	UIntLE crc32;
	UIntLE compressed_size;
	UIntLE uncompressed_size;
	UShortLE filename_len;
	UShortLE extra_field_len;
	UShortLE comment_len;
	UShortLE disk_number_start;
	UShortLE internal_attr;
	UIntLE external_attr;
	UIntLE relative_offset;
}

struct ZipEOCD @packed @private
{
	UIntLE signature;
	UShortLE disk_number;
	UShortLE cd_disk_number;
	UShortLE num_entries_this_disk;
	UShortLE num_entries;
	UIntLE cd_size;
	UIntLE cd_offset;
	UShortLE comment_len;
}

const uint ZIP_LFH_SIG @private = 0x04034B50;
const uint ZIP_CDH_SIG @private = 0x02014B50;
const uint ZIP_EOCD_SIG @private = 0x06054B50;
const uint ZIP64_EOCD_SIG @private = 0x06064B50;
const uint ZIP64_LOCATOR_SIG @private = 0x07064B50;

const ushort ZIP64_EXTRA_ID @private = 0x0001;
const ushort AEX_EXTRA_ID @private = 0x9901;

struct Zip64EOCD @packed @private
{
	UIntLE signature;
	LongLE size; // Size of remaining record
	UShortLE version_made;
	UShortLE version_needed;
	UIntLE disk_num;
	UIntLE disk_start;
	LongLE count_this_disk;
	LongLE count_total;
	LongLE size_cd;
	LongLE offset_cd;
	// char[] custom_data;
}

struct Zip64Locator @packed @private
{
	UIntLE signature;
	UIntLE disk_start;
	LongLE offset_eocd;
	UIntLE total_disks;
}

struct Zip64ExtraField @private
{
	ushort header_id;
	ushort size;
	long uncompressed_size;
	long compressed_size;
	long offset;
	uint disk_start;
}

fn ushort time_to_dos_time(Time t) @private
{
	long seconds = (long)t / 1_000_000;
	int s = (int)(seconds % 60);
	int m = (int)((seconds / 60) % 60);
	int h = (int)((seconds / 3600) % 24);
	return (ushort)(((h & 0x1F) << 11) | ((m & 0x3F) << 5) | ((s / 2) & 0x1F));
}

fn ushort time_to_dos_date(Time t) @private
{
	long seconds = (long)t / 1_000_000;
	long days = seconds / 86400;

	if (days < 3652) return (ushort)((0 << 9) | (1 << 5) | 1); // 1980-01-01

	days -= 3652;
	int year = 0;
	while (true)
	{
		int y = 1980 + year;
		bool is_leap = (y % 4 == 0 && y % 100 != 0) || (y % 400 == 0);
		int year_days = is_leap ? 366 : 365;
		if (days < (long)year_days) break;
		days -= (long)year_days;
		year++;
	}

	int[12] month_days = { 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31 };
	int y = 1980 + year;
	if ((y % 4 == 0 && y % 100 != 0) || (y % 400 == 0)) month_days[1] = 29;

	int month = 0;
	while (days >= (long)month_days[month])
	{
		days -= (long)month_days[month];
		month++;
	}

	int day = (int)days + 1;
	month++;
	return (ushort)(((year & 0x7F) << 9) | ((month & 0xF) << 5) | (day & 0x1F));
}

fn Time dos_date_time_to_time(ushort dos_date, ushort dos_time) @private
{
	int sec = (int)((dos_time & 0x1F) * 2u);
	int min = (int)((dos_time >> 5) & 0x3F);
	int hour = (int)((dos_time >> 11) & 0x1F);

	int day = (int)(dos_date & 0x1F);
	int month = (int)((dos_date >> 5) & 0xF);
	int year = (int)((dos_date >> 9) & 0x7F) + 1980;

	if (day == 0) day = 1;
	if (month == 0) month = 1;
	if (month > 12) month = 12;

	// 1970 to 1980 is 3652 days
	long total_days = 3652;

	for (int y = 1980; y < year; y++)
	{
		bool is_leap = (y % 4 == 0 && y % 100 != 0) || (y % 400 == 0);
		total_days += is_leap ? 366 : 365;
	}

	bool is_leap_year = (year % 4 == 0 && year % 100 != 0) || (year % 400 == 0);
	int[12] mdays = { 31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31 };
	if (is_leap_year) mdays[1] = 29;

	for (int i = 0; i < month - 1; i++)
	{
		total_days += mdays[i];
	}

	total_days += (long)(day - 1);

	long total_seconds = total_days * 86400;
	total_seconds += (long)hour * 3600;
	total_seconds += (long)min * 60;
	total_seconds += (long)sec;

	return (Time)(total_seconds * 1_000_000);
}

fn bool is_valid_utf8(char[] bytes) @private
{
	sz i = 0;
	while (i < bytes.len)
	{
		char lead = bytes[i];
		switch (lead)
		{
			case 0x00..0x7F:
				i++;
			case 0xC2..0xDF:
				if (i + 1 >= bytes.len || (bytes[i + 1] & 0xC0) != 0x80) return false;
				i += 2;
			case 0xE0..0xEF:
				if (i + 2 >= bytes.len) return false;
				char b1 = bytes[i + 1];
				char b2 = bytes[i + 2];
				if ((b1 & 0xC0) != 0x80 || (b2 & 0xC0) != 0x80) return false;
				if (lead == 0xE0 && b1 < 0xA0) return false;
				if (lead == 0xED && b1 >= 0xA0) return false;
				i += 3;
			case 0xF0..0xF4:
				if (i + 3 >= bytes.len) return false;
				char b1 = bytes[i + 1];
				char b2 = bytes[i + 2];
				char b3 = bytes[i + 3];
				if ((b1 & 0xC0) != 0x80 || (b2 & 0xC0) != 0x80 || (b3 & 0xC0) != 0x80) return false;
				if (lead == 0xF0 && b1 < 0x90) return false;
				if (lead == 0xF4 && b1 >= 0x90) return false;
				i += 4;
			default:
				return false;
		}
	}
	return true;
}

fn bool? _find_eocd(File* f, long file_size, ZipEOCD* eocd, long* eocd_pos) @local
{
	long search_start = file_size > ZipEOCD::size + 65535LL ? file_size - (ZipEOCD::size + 65535LL) : 0;
	for (long pos = file_size - ZipEOCD::size; pos >= search_start; pos--)
	{
		f.seek(pos)!;
		UIntLE sig;
		if (io::read_any(f, &sig)! != 4) break;

		if (sig.val == ZIP_EOCD_SIG)
		{
			f.seek(pos)!;
			if (io::read_any(f, eocd)! == ZipEOCD::size)
			{
				// Data after the comment (padding, signatures, ...) is tolerated like unzip does.
				long expected_end = pos + ZipEOCD::size + eocd.comment_len.val;
				if (expected_end <= file_size)
				{
					*eocd_pos = pos;
					return true;
				}
			}
		}
		if (pos == 0) break;
	}
	return false;
}

alias ZipSpan @local = long[<2>];

<*
 Looks for the ZIP64 end of central directory record that precedes the end of central directory record.
 Returns false if there is none. Updates `cd_offset` and `num_entries` when found.
*>
fn bool? _read_zip64_cd(File* f, long eocd_pos, long* cd_offset, long* num_entries) @local
{
	long locator_pos = eocd_pos - Zip64Locator::size;
	if (locator_pos < 0) return false;

	f.seek(locator_pos)!;
	Zip64Locator locator;
	if (io::read_any(f, &locator)! != Zip64Locator::size) return false;
	if (locator.signature.val != ZIP64_LOCATOR_SIG) return false;

	// The ZIP64 record comes before the locator.
	long record_pos = locator.offset_eocd.val;
	if (record_pos < 0 || record_pos > locator_pos - Zip64EOCD::size) return CORRUPTED_DATA~;
	f.seek(record_pos)!;
	Zip64EOCD eocd64;
	if (catch io::read_any(f, &eocd64)) return CORRUPTED_DATA~;
	if (eocd64.signature.val != ZIP64_EOCD_SIG) return CORRUPTED_DATA~;

	*cd_offset = eocd64.offset_cd.val;
	*num_entries = eocd64.count_total.val;
	return true;
}

fn String? _decode_filename(Allocator allocator, char[] raw_name, bool is_utf8) @local
{
	if (is_utf8 || is_valid_utf8(raw_name))
	{
		return (String)raw_name;
	}
	String name = (String)codepage::decode(allocator, raw_name, CP437)!!;
	alloc::free(allocator, raw_name.ptr);
	return name;
}

fn void? _parse_zip64_extra(char[] extra_field, ZipCDH* cdh, long* uncompressed_size, long* compressed_size, long* offset) @local
{
	ByteReader reader = { .bytes = extra_field };
	while (reader.available()! >= 4)
	{
		ushort id = io::read_le_ushort(&reader)!;
		ushort size = io::read_le_ushort(&reader)!;

		if (id == ZIP64_EXTRA_ID)
		{
			int remaining = size;
			if (cdh.uncompressed_size.val == 0xFFFFFFFF && remaining >= 8)
			{
				*uncompressed_size = io::read_le_long(&reader)!;
				remaining -= 8;
			}
			if (cdh.compressed_size.val == 0xFFFFFFFF && remaining >= 8)
			{
				*compressed_size = io::read_le_long(&reader)!;
				remaining -= 8;
			}
			if (cdh.relative_offset.val == 0xFFFFFFFF && remaining >= 8)
			{
				*offset = io::read_le_long(&reader)!;
				remaining -= 8;
			}
			break;
		}
		reader.seek(size, FROM_CURSOR)!;
	}
}

fn bool _is_directory_entry(String name, ushort version_made_by, uint external_attr) @local
{
	if (name.ends_with("/") || name.ends_with("\\")) return true;
	ushort host_system = version_made_by >> 8;
	if (host_system == 0 || host_system == 10) // MS-DOS or NTFS
	{
		if ((external_attr & 0x10) != 0) return true;
	}
	else if (host_system == 3) // Unix
	{
		if (((external_attr >> 16) & 0x4000) != 0) return true;
	}
	return false;
}

fn ZipEntry? _parse_zip_cd_entry(File* f, Allocator allocator) @local
{
	ZipCDH cdh;
	if (io::read_any(f, &cdh)! != ZipCDH::size) return CORRUPTED_DATA~;
	if (cdh.signature.val != ZIP_CDH_SIG) return CORRUPTED_DATA~;

	char[] raw_name = alloc::alloc_array(allocator, char, cdh.filename_len.val);
	defer catch alloc::free(allocator, raw_name);
	if (raw_name.len && io::read_buffer(f, raw_name)! != (sz)cdh.filename_len.val) return CORRUPTED_DATA~;

	String name = _decode_filename(allocator, raw_name, (cdh.flags.val & 0x0800) != 0)!;
	raw_name = {};
	defer catch alloc::free(allocator, name);

	char[] extra_field;
	if (cdh.extra_field_len.val > 0)
	{
		extra_field = alloc::alloc_array(allocator, char, cdh.extra_field_len.val);
		defer catch alloc::free(allocator, extra_field);
		io::read_all(f, extra_field)!;
	}
	defer alloc::free(allocator, extra_field);

	f.seek(cdh.comment_len.val, FROM_CURSOR)!;

	long uncompressed_size = cdh.uncompressed_size.val;
	long compressed_size = cdh.compressed_size.val;
	long offset = cdh.relative_offset.val;

	if (cdh.uncompressed_size.val == 0xFFFFFFFF || cdh.compressed_size.val == 0xFFFFFFFF || cdh.relative_offset.val == 0xFFFFFFFF)
	{
		_parse_zip64_extra(extra_field, &cdh, &uncompressed_size, &compressed_size, &offset)!;
	}

	if (uncompressed_size < 0 || compressed_size < 0) return CORRUPTED_DATA~;

	return {
		.name = name,
		.uncompressed_size = uncompressed_size,
		.compressed_size = compressed_size,
		.crc32 = cdh.crc32.val,
		.offset = offset,
		.method = cdh.method,
		.last_mod_time = cdh.last_mod_time.val,
		.last_mod_date = cdh.last_mod_date.val,
		.is_directory = _is_directory_entry(name, cdh.version_made_by.val, cdh.external_attr.val),
		.is_encrypted = (cdh.flags.val & 1) != 0
	};
}

fn void? _write_cd_entry(File* f, Allocator allocator, ZipEntry* entry, long* cd_size) @local
{
	ZipCDH cdh = {
		.signature.val = ZIP_CDH_SIG,
		.version_made_by.val = 45, // 4.5 for ZIP64
		.version_needed.val = 45,
		.flags.val = 0x0800, // UTF-8 flag, same as the local header
		.method = entry.method,
		.last_mod_time.val = entry.last_mod_time,
		.last_mod_date.val = entry.last_mod_date,
		.crc32.val = entry.crc32,
		.filename_len.val = (ushort)entry.name.len,
	};

	bool is_zip64 = entry.uncompressed_size >= 0xFFFFFFFF || entry.compressed_size >= 0xFFFFFFFF || entry.offset >= 0xFFFFFFFF;

	char[] extra_data;
	if (is_zip64)
	{
		cdh.compressed_size.val = 0xFFFFFFFF;
		cdh.uncompressed_size.val = 0xFFFFFFFF;
		cdh.relative_offset.val = 0xFFFFFFFF;

		// Header(4) + Uncomp(8) + Comp(8) + Offset(8)
		ushort extra_size = 28;
		extra_data = alloc::alloc_array(allocator, char, extra_size);
		bitorder::write(ZIP64_EXTRA_ID, extra_data[:2], UShortLE);
		bitorder::write((ushort)(extra_size - 4), extra_data[2:2], UShortLE);
		bitorder::write(entry.uncompressed_size, extra_data[4:8], LongLE);
		bitorder::write(entry.compressed_size, extra_data[12:8], LongLE);
		bitorder::write(entry.offset, extra_data[20:8], LongLE);

		cdh.extra_field_len.val = extra_size;
	}
	else
	{
		cdh.compressed_size.val = (uint)entry.compressed_size;
		cdh.uncompressed_size.val = (uint)entry.uncompressed_size;
		cdh.relative_offset.val = (uint)entry.offset;
	}

	// Set external attributes (MS-DOS compatibility).
	// 0x10 is the DOS directory attribute.
	cdh.external_attr.val = (uint)(entry.is_directory ? 0x10 : 0);

	io::write_any(f, &cdh)!;
	f.write(entry.name)!;
	if (is_zip64)
	{
		f.write(extra_data)!;
		alloc::free(allocator, extra_data);
	}

	long entry_record_size = (long)ZipCDH::size + entry.name.len + cdh.extra_field_len.val;
	if (*cd_size + entry_record_size <= 0) return io::OVERFLOW~;
	*cd_size += entry_record_size;
}

fn void? _write_eocd_records(File* f, Allocator allocator, sz num_entries, long cd_size, long cd_offset, String comment) @local
{
	bool cd_zip64 = num_entries >= 0xFFFF || cd_size >= 0xFFFFFFFF || cd_offset >= 0xFFFFFFFF;

	if (cd_zip64)
	{
		long eocd64_offset = f.cursor()!;

		Zip64EOCD eocd64 = {
			.signature.val = ZIP64_EOCD_SIG,
			.size.val = (ulong)(Zip64EOCD::size - 12),
			.version_made.val = 45,
			.version_needed.val = 45,
			.count_this_disk.val = num_entries,
			.count_total.val = num_entries,
			.size_cd.val = cd_size,
			.offset_cd.val = cd_offset,
		};

		io::write_any(f, &eocd64)!;

		Zip64Locator locator = {
			.signature.val = ZIP64_LOCATOR_SIG,
			.disk_start.val = 0,
			.offset_eocd.val = eocd64_offset,
			.total_disks.val = 1,
		};

		io::write_any(f, &locator)!;
	}

	char[] encoded_comment;
	if (comment.len > 0)
	{
		char[]? res = codepage::encode(allocator, comment, CodePage.CP437);
		if (try res)
		{
			encoded_comment = res;
			if (encoded_comment.len > 0xFFFF)
			{
				alloc::free(allocator, encoded_comment.ptr);
				return INVALID_ARGUMENT~;
			}
		}
	}
	defer if (encoded_comment.ptr) alloc::free(allocator, encoded_comment);

	ZipEOCD eocd = {
		.signature.val = ZIP_EOCD_SIG,
		.num_entries_this_disk.val = (ushort)(num_entries >= 0xFFFF ? 0xFFFF : (ushort)num_entries),
		.num_entries.val = (ushort)(num_entries >= 0xFFFF ? 0xFFFF : (ushort)num_entries),
		.cd_size.val = (uint)(cd_size >= 0xFFFFFFFF ? 0xFFFFFFFF : (uint)cd_size),
		.cd_offset.val = (uint)(cd_offset >= 0xFFFFFFFF ? 0xFFFFFFFF : (uint)cd_offset),
		.comment_len.val = (ushort)encoded_comment.len,
	};

	io::write_any(f, &eocd)!;

	if (encoded_comment.len > 0)
	{
		f.write(encoded_comment)!;
	}
}
fn void? _init_aex_reader(File* f, ZipEntry* entry, ZipLFH* lfh, String password, ZipEntryReader* reader) @local
{
	if (entry.method != AEX) return ENCRYPTED_FILE~;
	if (!password.len) return PASSWORD_NEEDED~;

	char aex_strength;
	ushort aex_method;
	ushort aex_version;

	f.seek(lfh.filename_len.val, FROM_CURSOR)!;
	long end = f.cursor()! + lfh.extra_field_len.val;
	while (f.cursor()! < end)
	{
		ushort id = io::read_le_ushort(f)!;
		ushort size = io::read_le_ushort(f)!;

		if (id == AEX_EXTRA_ID)
		{
			aex_version = io::read_le_ushort(f)!;
			io::read_le_ushort(f)!;
			aex_strength = f.read_byte()!;
			aex_method = io::read_le_ushort(f)!;
			continue;
		}
		f.seek(size, FROM_CURSOR)!;
	}
	if (!aex_version) return CORRUPTED_DATA~;

	AesType aes_type;
	sz key_len;
	switch (aex_strength)
	{
		case 1: key_len = 16; aes_type = AES128;
		case 2: key_len = 24; aes_type = AES192;
		case 3: key_len = 32; aes_type = AES256;
		default: return CORRUPTED_DATA~;
	}
	sz salt_len = key_len / 2;

	@pool()
	{
		char[] buf = mem::temp_array(char, salt_len + 2);
		buf = io::read_buffer_to_end(f, buf)!;

		if (buf.len < salt_len + 2) return CORRUPTED_DATA~;

		char[] salt        = buf[0:salt_len];
		char[] pv_stored   = buf[salt_len:2];

		long cipher_len = entry.compressed_size - salt_len - 2L - 10L;
		if (cipher_len < 0 || cipher_len > sz::max) return CORRUPTED_DATA~;

		char[] cipher = alloc::alloc_array_try(tmem, char, (sz)cipher_len)!;
		cipher = io::read_buffer_to_end(f, cipher)!;
		if (cipher.len != cipher_len) return CORRUPTED_DATA~;

		char[] hmac_stored = mem::temp_array(char, 10);
		hmac_stored = io::read_buffer_to_end(f, hmac_stored)!;
		if (hmac_stored.len != 10) return CORRUPTED_DATA~;

		sz dk_len = key_len * 2 + 2;
		char[] dk = mem::temp_array(char, dk_len);
		sha1::pbkdf2(password, salt, 1000, dk);

		char[] aes_key = dk[0:key_len];
		char[] mac_key = dk[key_len:key_len];
		char[] pv_derived = dk[key_len * 2:2];

		if (pv_stored != pv_derived) return PASSWORD_MISMATCH~;

		char[*] hmac_calc = sha1::hmac(mac_key, cipher);
		if (hmac_stored[:10] != hmac_calc[:10]) return CORRUPTED_DATA~;

		char[16] iv = { [0] = 1 };
		reader.adapter.aes.init(aes_type, aes_key, iv[..], CTR_LE);
	};

	reader.adapter.aex = aex_version;
	reader.adapter.start_offset += (long)salt_len + 2;
	reader.adapter.size = entry.compressed_size - salt_len - 2 - 10;
	reader.method = (ZipMethod)aex_method;
}
