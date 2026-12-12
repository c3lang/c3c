<* POSIX Regex engine based on musl libc (parallel TNFA scheme).

 WARNING: The regex API is not settled, so MAY break arbitrarily between 0.0.1 versions.
          the implementation is final when the code moves from std::encoding::experimental::regex
          to std::encoding::regex

 **Usage:**
 ```
 fn void main()
 {
     Regex re = regex::compile(mem, "(\\w+)@(\\w+)", EXTENDED)!!;
     defer re.free();

     // Capture group extraction
     if (try Match[] m = re.exec(tmem, "user@domain.com"))
     {
         io::printfn("User: %s, Domain: %s", m[1], m[2]);
     }

     // Convenience helpers
     bool matched = re.matches("test@domain.com");
     String replaced = re.treplace("user@domain.com", "admin@domain.com")!!;
 }
 ```

**Supported:**
  - POSIX Extended (ERE) and Basic (BRE) regular expressions.
  - Capture groups and submatch extraction.
  - BRE backreferences (\1 to \9) with backtracking execution fallback.
  - Word boundaries (\b, \B, \<, \>) and shorthands (\w, \W, \s, \S, \d, \D).
  - Control escapes (\t, \n, \r, \f, \a, \e) and hex escapes (\xHH, \x{HHHH}).
  - Multi-byte UTF-8 character matching.

**Not supported:**
  - Non-capturing groups (?:...), atomic groups (?>...), or branch resets.
  - Lookarounds, possessive quantifiers, or PCRE anchors (\A, \z, \Z, \G).
  - Inline flags ((?i), (?m), etc.) or inline comments ((?#...)).
  - Named capture groups ((?P<name>...)) or named backreferences (\k<name>).
  - Unicode character properties (\p{...}, \P{...}).
  - POSIX collation elements [[.col.]] or equivalence classes [[=eq=]].

*>
module std::encoding::experimental::regex;

import std::io;
import std::collections::list;
import std::math;

constset CompileFlags
{
	<* Enable POSIX Extended Regular Expression (ERE) syntax. Defaults to Basic (BRE). *>
	EXTENDED    = 1 << 0,

	<* Perform case-insensitive matching. *>
	IGNORE_CASE = 1 << 1,

	<*
	 Newline-sensitive matching:
	 - `.` does not match `\n`.
	 - `[^...]` does not match `\n`.
	 - `^` matches at string start and after each `\n`.
	 - `$` matches at string end and before each `\n`.
	*>
	NEWLINE     = 1 << 2,
}

constset ExecFlags
{
	<* Do not treat the start of the string as the beginning of a line (`^` will not match at offset 0). *>
	NOT_BOL = 1 << 0,

	<* Do not treat the end of the string as the end of a line (`$` will not match at the final offset). *>
	NOT_EOL = 1 << 1,
}

excuse
{
	<* The pattern did not match anywhere in the input. *>
	NO_MATCH,

	<* The Regex instance is uninitialized or has already been freed. *>
	UNINITIALIZED_REGEX,

	<* POSIX collation elements [[.col.]] and equivalence classes [[=eq=]] are not supported. *>
	UNSUPPORTED_COLLATION,

	<* Unknown or malformed character class name inside `[:...:]`. *>
	INVALID_CHAR_CLASS,

	<* Pattern ends with a trailing unescaped backslash. *>
	TRAILING_BACKSLASH,

	<* Invalid backreference index or reference to undefined subexpression. *>
	INVALID_BACKREF,

	<* Missing closing bracket `]` in bracket expression. *>
	UNCLOSED_BRACKET,

	<* Unbalanced parentheses: missing closing `)` or unmatched `)`. *>
	UNBALANCED_PAREN,

	<* Missing closing brace `}` in hex escape sequence `\x{...}`. *>
	UNCLOSED_HEX_ESCAPE,

	<* Invalid or unterminated interval quantifier in `{m,n}` (e.g. m > n, value > 255, or missing `}`). *>
	INVALID_INTERVAL,

	<* Invalid character range in bracket expression (e.g. `[z-a]`). *>
	INVALID_CHAR_RANGE,

	<* Repetition operator without a preceding valid expression, or invalid repetition token in BRE. *>
	INVALID_REPETITION,

	<* Pattern exceeds engine complexity limits (length, bracket size, nesting depth, state count, or transitions). *>
	PATTERN_TOO_COMPLEX
}

struct Regex
{
	<* The number of subexpressions in regex *>
	sz    re_nsub;
	<* internal TNFA pointer *>
	Tnfa* __tnfa;
}

<* Free all resources held by a compiled regex. *>
fn void Regex.free(&self) => re_free(self);

<*
 Compile a POSIX regex pattern into a `Regex`.

 @param allocator : "Allocator used to persist the compiled regex."
 @param pattern   : "The regex pattern string."
 @param cflags    : "Compile flags: EXTENDED | IGNORE_CASE | NEWLINE."
 @return? UNSUPPORTED_COLLATION, INVALID_CHAR_CLASS, TRAILING_BACKSLASH, INVALID_BACKREF, UNCLOSED_BRACKET, UNBALANCED_PAREN, UNCLOSED_HEX_ESCAPE, INVALID_INTERVAL, INVALID_CHAR_RANGE, INVALID_REPETITION : "Invalid pattern syntax"
 @return? PATTERN_TOO_COMPLEX : "Pattern complexity limit exceeded"
 @return? mem::OUT_OF_MEMORY : "Allocation failure"
 @return "The compiled `Regex`."
*>
fn Regex? compile(Allocator allocator, String pattern, CompileFlags cflags = {})
{
	Regex preg;
	re_compile(&preg, pattern, cflags, allocator)!;
	return preg;
}

<*
 Execute a compiled regex against a string.

 Returns a slice of `Match` structures. By default, it automatically detects and
 returns exactly the number of capture groups defined in the pattern (plus group 0).

 @param allocator     : "Allocator used to persist the returned matches."
 @param str           : "The input string to search."
 @param max_captures  : "The maximum number of match slots to return (including the full match at index 0)."
 @param eflags        : "Execute flags: NOT_BOL and NOT_EOL."
 @return? NO_MATCH    : "No match found"
 @return? UNINITIALIZED_REGEX : "Uninitialized or freed regex instance"
 @return? mem::OUT_OF_MEMORY : "Allocation failure during execution"
 @return? mem::INVALID_ALLOC_SIZE : "Allocation failure due to too large allocation size"
 @return "A slice of matches."
*>
fn Match[]? Regex.exec(&self, Allocator allocator, String str, sz max_captures = 0, ExecFlags eflags = {})
{
	if (max_captures == 0 || max_captures > self.re_nsub + 1)
	{
		max_captures = self.re_nsub + 1;
	}

	RegMatch[] matches = mem::talloc_array(RegMatch, max_captures);
	re_exec(self, str, max_captures, matches, eflags, null)!;

	Match[] res = alloc::new_array_try(allocator, Match, max_captures)!;

	for (sz i = 0; i < max_captures; i++)
	{
		res[i] = _build_match(str, matches[i]);
	}
	return res;
}

<* Temporary-allocating variant of `exec`. *>
fn Match[]? Regex.texec(&self, String str, sz max_captures = 0, ExecFlags eflags = {}) @inline
{
	return self.exec(tmem, str, max_captures, eflags);
}

<*
 Check if the regex pattern matches the string anywhere.

 Returns false if no match is found or if the regex is uninitialized or freed.

 @param str    : "The input string to search."
 @param eflags : "Execute flags."
 @return "True if a match is found, false otherwise."
*>
fn bool Regex.matches(&self, String str, ExecFlags eflags = {}) =>
	@ok(re_exec(self, str, 0, null, eflags, null));

<*
 Find all non-overlapping matches of the regex in the string.

 @param allocator : "Allocator used to persist the returned matches."
 @param str       : "The input string to search."
 @param eflags    : "Execute flags."
 @return? UNINITIALIZED_REGEX : "Uninitialized or freed regex instance"
 @return? mem::OUT_OF_MEMORY : "Allocation failure"
 @return "A slice of matches."
*>
fn Match[]? Regex.find_all(&self, Allocator allocator, String str, ExecFlags eflags = {}) => @pool()
{
	Tnfa* tnfa = self.__tnfa;
	if (!tnfa) return UNINITIALIZED_REGEX~;

	List{Match} list;
	list.init(tmem);

	RegexScratchpad scratch_store;
	RegexScratchpad* scratch = null;
	if (!tnfa.have_backrefs)
	{
		scratch_init(&scratch_store, (sz)tnfa.num_states, (sz)tnfa.num_tags);
		scratch = &scratch_store;
	}

	int offset = 0;
	ExecFlags current_flags = eflags;
	while (offset <= str.len)
	{
		int prev_c = 0;
		if (offset > 0)
		{
			sz back = 1;
			while (back < 4 && offset > back && (str[offset - back] & 0xC0) == 0x80)
			{
				back++;
			}
			int char_len = 0;
			prev_c = decode_utf8_slice(str, offset - back, &char_len);
		}

		String sub = str[offset ..];
		RegMatch match;
		if (catch err = re_exec(self, sub, 1, &match, current_flags, scratch, prev_c))
		{
			if (err == NO_MATCH) break;
			return err~;
		}

		if (match.rm_so == -1 || match.rm_eo == -1) break;

		list.push(_build_match(sub, match, offset));

		offset += match.rm_eo;
		if (match.rm_so == match.rm_eo)
		{
			int len = 0;
			decode_utf8_slice(str, offset, &len);
			offset += (len > 0) ? len : 1;
		}
		current_flags |= NOT_BOL;
	}

	return list.to_array(allocator);
}

<* Temporary-allocating variant of `find_all`. *>
fn Match[]? Regex.tfind_all(&self, String str, ExecFlags eflags = {}) @inline
{
	return self.find_all(tmem, str, eflags);
}

macro String? @_replace_impl(self, Allocator allocator, String str, #repl, bool replace_all, ExecFlags eflags) @private
{
	$if $Typeof(#repl) != String && $Typeof(#repl) != ReplaceFn:
		$error "repl must be a String or ReplaceFn";
	$endif
	Match[] matches = self.find_all(allocator, str, eflags)!;
	defer alloc::free(allocator, matches);

	if (matches.len == 0)
	{
		return str.copy(allocator);
	}

	DString ds;
	ds.init(allocator, str.len);

	sz last_offset = 0;
	foreach (idx, m : matches)
	{
		if (!replace_all && idx > 0) break;

		RegOff match_start = m.start;
		RegOff match_end = m.end;

		if (match_start > last_offset)
		{
			ds.append(str[last_offset : match_start - last_offset]);
		}

		$if ($Typeof(#repl) == String):
			ds.append(#repl);
		$else
			ds.append(#repl(m));
		$endif

		last_offset = match_end;
	}

	if (last_offset < str.len)
	{
		ds.append(str[last_offset ..]);
	}

	String res = ds.copy_str(allocator);
	ds.free();
	return res;
}

<*
 Replace matches of the pattern in the string with the replacement string.

 @param allocator   : "Allocator used to persist the resulting string."
 @param str         : "The input string to search and modify."
 @param replacement : "The replacement string."
 @param replace_all : "If true (default), replaces all matches. If false, replaces only the first match."
 @param eflags      : "Execute flags."
 @return? Regex.find_all!
 @return "The modified string."
*>
fn String? Regex.replace(&self, Allocator allocator, String str, String replacement, bool replace_all = true, ExecFlags eflags = {}) =>
	@_replace_impl(self, allocator, str, replacement, replace_all, eflags);

<* Temporary-allocating variant of `replace`. *>
fn String? Regex.treplace(&self, String str, String replacement, bool replace_all = true, ExecFlags eflags = {}) @inline =>
	self.replace(tmem, str, replacement, replace_all, eflags);

alias ReplaceFn = fn String(Match match);

<*
 Replace matches of the pattern in the string using a callback function.

 @param allocator   : "Allocator used to persist the resulting string."
 @param str         : "The input string to search and modify."
 @param func        : "Callback function called for each match to return the replacement String."
 @param replace_all : "If true (default), replaces all matches. If false, replaces only the first match."
 @param eflags      : "Execute flags."
 @return? Regex.find_all!
 @return "The modified string."
*>
fn String? Regex.replace_fn(&self, Allocator allocator, String str, ReplaceFn func, bool replace_all = true, ExecFlags eflags = {}) =>
	@_replace_impl(self, allocator, str, func, replace_all, eflags);

<* Temporary-allocating variant of `replace_fn`. *>
fn String? Regex.treplace_fn(&self, String str, ReplaceFn func, bool replace_all = true, ExecFlags eflags = {}) @inline =>
	self.replace_fn(tmem, str, func, replace_all, eflags);

<*
 Find the first match of the pattern in the string.

 Returns a single `Match` struct for the top-level match.

 @param str    : "The input string to search."
 @param eflags : "Execute flags."
 @return? NO_MATCH : "No match found"
 @return? UNINITIALIZED_REGEX : "Uninitialized or freed regex instance"
 @return? mem::OUT_OF_MEMORY : "Allocation failure"
 @return "A single `Match` struct for the top-level match."
*>
fn Match? Regex.first_match(&self, String str, ExecFlags eflags = {})
{
	RegMatch match;
	re_exec(self, str, 1, &match, eflags, null)!;
	if (match.rm_so == -1 || match.rm_eo == -1) return NO_MATCH~;
	return _build_match(str, match);
}

<*
 Escapes special regex characters in `pattern` so that the returned string can be matched literally.

 @param allocator : "Allocator used to allocate the escaped string."
 @param pattern   : "The raw input string to escape."
 @return "The escaped pattern string."
*>
fn String escape(Allocator allocator, String pattern)
{
	DString ds;
	ds.init(allocator, pattern.len * 2);
	foreach (char c : pattern)
	{
		switch (c)
		{
			case '.': case '*': case '+': case '?': case '^': case '$':
			case '(': case ')': case '[': case ']': case '{': case '}':
			case '|': case '\\':
				ds.append_char('\\');
				ds.append_char(c);
			default:
				ds.append_char(c);
		}
	}
	String res = ds.copy_str(allocator);
	ds.free();
	return res;
}

<* Temporary-allocating variant of `escape`. *>
fn String tescape(String pattern) @inline => escape(tmem, pattern);

<*
 Split the string around matches of the pattern.

 @param allocator  : "Allocator used to allocate the result array."
 @param str        : "The input string to split."
 @param max        : "Maximum number of parts (0 means unlimited)."
 @param skip_empty : "If true, empty string parts are omitted."
 @param eflags     : "Execute flags."
 @return? Regex.find_all!, mem::INVALID_ALLOC_SIZE
 @return "An array of split string parts."
*>
fn String[]? Regex.split(&self, Allocator allocator, String str, sz max = 0, bool skip_empty = false, ExecFlags eflags = {})
{
	Match[] matches = self.find_all(allocator, str, eflags)!;
	defer alloc::free(allocator, matches);

	sz capacity = matches.len + 1;
	String[] parts = alloc::new_array_try(allocator, String, capacity)!;

	sz count = 0;
	sz last_offset = 0;

	foreach (idx, m : matches)
	{
		if (max > 0 && count + 1 >= max)
		{
			break;
		}

		RegOff match_start = m.start;
		RegOff match_end = m.end;

		String part = str[last_offset : match_start - last_offset];
		if (!skip_empty || part.len > 0)
		{
			parts[count] = part;
			count++;
		}
		last_offset = match_end;
	}

	String part = str[last_offset ..];
	if (!skip_empty || part.len > 0)
	{
		parts[count] = part;
		count++;
	}

	return parts[0 : count];
}

<* Temporary-allocating variant of `split`. *>
fn String[]? Regex.tsplit(&self, String str, sz max = 0, bool skip_empty = false, ExecFlags eflags = {}) @inline => self.split(tmem, str, max, skip_empty, eflags);

struct Match (Printable)
{
	String str;
	<* The byte offset where this match starts in the original string. -1 if unmatched. *>
	int start;
	<* Byte index of the first character after the match. -1 if unmatched. *>
	int end;
}

fn sz? Match.to_format(&self, Formatter* formatter) @dynamic => formatter.print(self.str);

fn String Match.str_view(&self) @inline => self.str;

fn bool Match.eq(&self, String other) @operator(==) @inline => self.str == other;

<*
 Returns a human-readable description for a given regex fault.
*>
fn String error_string(fault err)
{
	switch (err)
	{
		case NO_MATCH:              return "No match";
		case UNINITIALIZED_REGEX:   return "Uninitialized regex instance";
		case UNSUPPORTED_COLLATION: return "Unsupported collation sequence";
		case INVALID_CHAR_CLASS:    return "Invalid character class name";
		case TRAILING_BACKSLASH:    return "Trailing backslash";
		case INVALID_BACKREF:       return "Invalid back reference";
		case UNCLOSED_BRACKET:      return "Missing ']'";
		case UNBALANCED_PAREN:      return "Unbalanced parenthesis";
		case UNCLOSED_HEX_ESCAPE:   return "Missing '}' in hex escape";
		case INVALID_INTERVAL:      return "Invalid contents of {}";
		case INVALID_CHAR_RANGE:    return "Invalid character range";
		case INVALID_REPETITION:    return "Repetition not preceded by valid expression";
		case PATTERN_TOO_COMPLEX:   return "Pattern complexity limit exceeded";
		case mem::OUT_OF_MEMORY:    return "Out of memory";
		default:                    return "Unknown error";
	}
}

fn Match _build_match(String str, RegMatch match, RegOff offset = 0) @private @inline
{
	String view = "";
	RegOff so = match.rm_so;
	RegOff eo = match.rm_eo;
	if (so >= 0 && eo >= 0 && so <= eo && (sz)eo <= str.len)
	{
		view = str[so : (eo - so)];
	}
	Match m = {
		.str = view,
		.start = (so >= 0) ? offset + so : -1,
		.end   = (eo >= 0) ? offset + eo : -1
	};
	return m;
}

// ============================================================
//  Internal: engine constants
// ============================================================

alias RegOff @private = int;

struct RegMatch @private
{
	RegOff rm_so;
	RegOff rm_eo;
}

// Engine limits
const int RE_DUP_MAX         @private = 255;
const int CHAR_MAX_CODEPOINT @private = 0x10ffff;

// AST node types
const int LITERAL    @private = 0;
const int CATENATION @private = 1;
const int ITERATION  @private = 2;
const int UNION      @private = 3;

// Special code_min sentinel values for literal nodes
const int EMPTY      @private = -1;
const int ASSERTION  @private = -2;
const int TAG        @private = -3;
const int BACKREF    @private = -4;

// Assertion bits
const int ASSERT_AT_BOL         @private = 1;
const int ASSERT_AT_EOL         @private = 2;
const int ASSERT_CHAR_CLASS     @private = 4;
const int ASSERT_CHAR_CLASS_NEG @private = 8;
const int ASSERT_AT_BOW         @private = 16;
const int ASSERT_AT_EOW         @private = 32;
const int ASSERT_AT_WB          @private = 64;
const int ASSERT_AT_WB_NEG      @private = 128;
const int ASSERT_BACKREF        @private = 256;

const int TRE_TAG_MINIMIZE @private = 0;
const int TRE_TAG_MAXIMIZE @private = 1;

const int COPY_REMOVE_TAGS        @private = 1;
const int COPY_MAXIMIZE_FIRST_TAG @private = 2;

// ============================================================
//  Internal: Scratchpad & TNFA structures
// ============================================================

struct RegexScratchpad @local
{
	TreTnfaReach[] reach;
	TreTnfaReach[] reach_next;
	TreReachPos[]  reach_pos;
	TagId[]        tags_block;
	TagId[]        tmp_tags;
	TagId[]        match_tags;
	sz             capacity_states;
	sz             capacity_tags;
}

fn void scratch_init(RegexScratchpad* scratch, sz num_states, sz num_tags) @local
{
	scratch.capacity_states = num_states;
	scratch.capacity_tags = num_tags;

	scratch.reach = alloc::new_array(tmem, TreTnfaReach, num_states + 1);
	scratch.reach_next = alloc::new_array(tmem, TreTnfaReach, num_states + 1);
	scratch.reach_pos = alloc::alloc_array(tmem, TreReachPos, num_states);

	if (num_tags > 0)
	{
		scratch.tmp_tags = alloc::new_array(tmem, TagId, num_tags);
		scratch.match_tags = alloc::new_array(tmem, TagId, num_tags);
		scratch.tags_block = alloc::new_array(tmem, TagId, num_states * 2 * num_tags);
	}
	else
	{
		scratch.tmp_tags = {};
		scratch.match_tags = {};
		scratch.tags_block = {};
	}
}

typedef StateId @local @constinit = inline int;
typedef TagId @local @constinit = inline int;

struct TnfaTransition @local
{
	int              code_min;
	int              code_max;
	TnfaTransition*  state;
	StateId          state_id;
	TagId*           tags;
	int              assertions;
	int              u_class_or_backref;
	int*             neg_classes;
}

struct SubmatchData @local
{
	TagId  so_tag;
	TagId  eo_tag;
	int*   parents;
}

struct Tnfa @local
{
	TnfaTransition* transitions;
	int             num_transitions;
	TnfaTransition* initial;
	TnfaTransition* final;
	SubmatchData*   submatch_data;
	char*           firstpos_chars;
	int             first_char;
	sz              num_submatches;
	int*            tag_directions;
	int*            minimal_tags;
	int             num_tags;
	int             num_minimals;
	int             end_tag;
	int             num_states;
	CompileFlags    cflags;
	bool            have_backrefs;
	Allocator       allocator;
}

// ============================================================
//  Internal: AST structures
// ============================================================

struct PosAndTags @local
{
	StateId  position;
	int      code_min;
	int      code_max;
	TagId*   tags;
	int      assertions;
	int      backref;
	int      class;
	int*     neg_classes;
}

struct TreTnfaReach @local
{
	TnfaTransition* state;
	TagId*          tags;
}

struct TreReachPos @local
{
	RegOff  pos;
	TagId** tags;
}

struct TreBacktrackItem @local
{
	RegOff          pos;
	RegOff          pos_add_next;
	int             prev_c;
	TnfaTransition* state;
	StateId         state_id;
	int             next_c;
	TagId*          tags;
	int*            states_seen;
}

struct TreBacktrack @local
{
	TreBacktrackItem item;
	TreBacktrack*    prev;
	TreBacktrack*    next;
}

fn int tre_tag_order(int num_tags, int* tag_directions, TagId* t1, TagId* t2) @local @inline
{
	for (int i = 0; i < num_tags; i++)
	{
		if (tag_directions[i] == TRE_TAG_MINIMIZE)
		{
			if (t1[i] < t2[i]) return 1;
			if (t1[i] > t2[i]) return 0;
		}
		else
		{
			if (t1[i] > t2[i]) return 1;
			if (t1[i] < t2[i]) return 0;
		}
	}
	return 0;
}

struct AstNode @local
{
	int         type;
	void*       obj;
	bool        nullable;
	int         submatch_id;
	int         num_submatches;
	int         num_tags;
	PosAndTags* firstpos;
	PosAndTags* lastpos;
}

struct Literal @local
{
	int     code_min;
	int     code_max;
	StateId position;
	int     class;
	int*    neg_classes;
}

struct Catenation @local
{
	AstNode* left;
	AstNode* right;
}

struct Iteration @local
{
	AstNode* arg;
	int      min;
	int      max;
	bool     minimal;
}

typedef Union @local = Catenation;

// ============================================================
//  Internal: Stack
// ============================================================

union StackItem @local
{
	void* ptr;
	int   int_value;
}

struct Stack @local
{
	Allocator   allocator;
	int         size;
	int         max_size;
	int         increment;
	int         count;
	StackItem[] stack;
}

fn Stack* stack_new(Allocator allocator, int size, int max_size, int increment) @local
{
	Stack* s = alloc::new(allocator, Stack);
	if (!s) return null;
	s.stack = alloc::new_array_try(allocator, StackItem, size) ?? {};
	if (!s.stack.ptr) { alloc::free(allocator, s); return null; }
	s.allocator = allocator;
	s.size = size;
	s.max_size = max_size;
	s.increment = increment;
	s.count = 0;
	return s;
}

fn void stack_destroy(Stack* s) @local
{
	if (!s) return;
	alloc::free(s.allocator, s.stack);
	alloc::free(s.allocator, s);
}

<*
 @param [&inout] s
*>
fn void? stack_push(Stack* s, StackItem value) @local
{
	if (s.count < s.size)
	{
		s.stack[s.count++] = value;
	}
	else
	{
		if (s.size >= s.max_size) return PATTERN_TOO_COMPLEX~;
		int new_size = s.size.overflow_add(s.increment) ?? s.max_size;
		if (new_size > s.max_size) new_size = s.max_size;
		StackItem[] nb = alloc::realloc_array_try(s.allocator, s.stack, StackItem, new_size)!;
		s.stack = nb;
		s.size = new_size;
		s.stack[s.count++] = value;
	}
}

<*
 @param [&inout] s
*>
fn void? stack_push_int(Stack* s, int v) @local
{
	StackItem item; item.int_value = v;
	stack_push(s, item)!;
}

<*
 @param [&inout] s
*>
fn void? stack_push_ptr(Stack* s, void* v) @local
{
	StackItem item; item.ptr = v;
	stack_push(s, item)!;
}

<*
 @param [&inout] s
 @require s.count > 0
*>
fn int stack_pop_int(Stack* s) @local => s.stack[--s.count].int_value;

<*
 @param [&inout] s
 @require s.count > 0
*>
fn void* stack_pop_ptr(Stack* s) @local => s.stack[--s.count].ptr;

// ============================================================
//  AST constructors
// ============================================================

fn AstNode*? ast_new_node(Allocator arena, int type, void* obj) @local
{
	if (!obj) return mem::OUT_OF_MEMORY~;
	return alloc::new_try(arena, AstNode, { .type = type, .obj = obj, .nullable = false, .submatch_id = -1 });
}

fn AstNode*? ast_new_literal(Allocator arena, int code_min, int code_max, StateId position) @local
{
	Literal* lit = alloc::new_try(arena, Literal, { .code_min = code_min, .code_max = code_max, .position = position })!;
	defer catch alloc::free(arena, lit);
	return ast_new_node(arena, LITERAL, lit)!;
}

<*
 @param [&in] arg
 @require min >= 0
*>
fn AstNode*? ast_new_iter(Allocator arena, AstNode* arg, int min, int max, bool minimal) @local
{
	Iteration* iter = alloc::new_try(arena, Iteration, { .arg = arg, .min = min, .max = max, .minimal = minimal })!;
	defer catch alloc::free(arena, iter);

	AstNode* node = ast_new_node(arena, ITERATION, iter)!;
	if (node) node.num_submatches = arg.num_submatches;
	return node;
}

fn AstNode*? ast_binary(Allocator arena, AstNode* left, AstNode* right, int type_id) <Type> @local
{
	if (!left) return right;
	if (!right) return null;

	Type* binary = alloc::new_try(arena, Type, { .left = left, .right = right })!;
	defer catch alloc::free(arena, binary);

	AstNode* node = ast_new_node(arena, type_id, binary)!;
	if (node) node.num_submatches = left.num_submatches + right.num_submatches;
	return node;
}

fn AstNode*? ast_new_union(Allocator arena, AstNode* left, AstNode* right) @local
{
	return ast_binary{Union}(arena, left, right, UNION)!;
}

fn AstNode*? ast_new_catenation(Allocator arena, AstNode* left, AstNode* right) @local
{
	return ast_binary{Catenation}(arena, left, right, CATENATION)!;
}

// ============================================================
//  Parse context
// ============================================================

struct ParseCtx @local
{
	Allocator    mem;
	Stack*       stack;
	AstNode*     node;
	char*        cursor;
	char*        start;
	sz           submatch_id;
	StateId      position;
	int          max_backref;
	uint         backref_ok;
	CompileFlags cflags;
}

// ============================================================
//  Character class helpers
// ============================================================

fn bool is_word_char(int c) @local => c == '_' || (c >= 0 && c <= 255 && ascii::@is_alnum(c));

fn int hexval(int c) @local
{
	if (c - '0' < 10) return c - '0';
	c |= 32;
	if (c - 'a' < 6) return c - 'a' + 10;
	return -1;
}

fn int tre_ctype(ZString name) @local
{
	if (name.eq("alnum"))  return 1;
	if (name.eq("alpha"))  return 2;
	if (name.eq("blank"))  return 3;
	if (name.eq("cntrl"))  return 4;
	if (name.eq("digit"))  return 5;
	if (name.eq("graph"))  return 6;
	if (name.eq("lower"))  return 7;
	if (name.eq("print"))  return 8;
	if (name.eq("punct"))  return 9;
	if (name.eq("space"))  return 10;
	if (name.eq("upper"))  return 11;
	if (name.eq("xdigit")) return 12;
	return 0;
}

fn bool tre_isctype(int c, int class) @local
{
	if (c < 0 || c > 127) return false;
	switch (class)
	{
		case 1:  return ascii::@is_alnum(c);
		case 2:  return ascii::@is_alpha(c);
		case 3:  return c == ' ' || c == '\t';
		case 4:  return ascii::@is_cntrl(c);
		case 5:  return ascii::@is_digit(c);
		case 6:  return ascii::@is_graph(c);
		case 7:  return ascii::@is_lower(c);
		case 8:  return ascii::@is_print(c);
		case 9:  return ascii::@is_punct(c);
		case 10: return ascii::@is_space(c);
		case 11: return ascii::@is_upper(c);
		case 12: return ascii::@is_xdigit(c);
	}
	return false;
}

fn bool tre_neg_char_classes_match(int* classes, int wc, bool icase) @local
{
	int* c = classes;
	while (*c != 0)
	{
		if (!icase)
		{
			if (tre_isctype(wc, *c)) return true;
		}
		else
		{
			if (tre_isctype(ascii::@to_lower((char)wc), *c) ||
				tre_isctype(ascii::@to_upper((char)wc), *c)) return true;
		}
		c++;
	}
	return false;
}

// ============================================================
//  Macro expansions: \w \s \d etc.
// ============================================================

fn ZString tre_expand_macro(char c) @local
{
	switch (c)
	{
		case 't': return "\t";
		case 'n': return "\n";
		case 'r': return "\r";
		case 'f': return "\f";
		case 'a': return "\a";
		case 'e': return "\x1b";
		case 'w': return "[[:alnum:]_]";
		case 'W': return "[^[:alnum:]_]";
		case 's': return "[[:space:]]";
		case 'S': return "[^[:space:]]";
		case 'd': return "[[:digit:]]";
		case 'D': return "[^[:digit:]]";
		default:  return null;
	}
}

// ============================================================
//  Parser implementation
// ============================================================

fn int add_icase_literals(Literal* ls, int* ls_len, int min, int max) @local
{
	int start_lower = (min > 'a') ? min : 'a';
	int end_lower = (max < 'z') ? max : 'z';
	if (start_lower <= end_lower)
	{
		if (*ls_len >= 256) return -1;
		ls[*ls_len] = {
			.code_min = start_lower - 32l,
			.code_max = end_lower - 32l,
			.class = 0,
			.neg_classes = null,
			.position = -1
		};
		(*ls_len)++;
	}

	int start_upper = (min > 'A') ? min : 'A';
	int end_upper = (max < 'Z') ? max : 'Z';
	if (start_upper <= end_upper)
	{
		if (*ls_len >= 256) return -1;
		ls[*ls_len] = {
			.code_min = start_upper + 32l,
			.code_max = end_upper + 32l,
			.class = 0,
			.neg_classes = null,
			.position = -1
		};
		(*ls_len)++;
	}

	return 0;
}

// s points to the first character after opening '['.
fn void? parse_bracket(ParseCtx* ctx, char* s) @local
{
	bool negate = (*s == '^');
	if (negate) { s++; }
	char* contents_start = s;

	Literal[256] ls;
	int ls_len = 0;
	int[64] neg_classes;
	int neg_len = 0;

	for (;;)
	{
		if (!*s) return UNCLOSED_BRACKET~;
		if (*s == ']' && s != contents_start)
		{
			ctx.cursor = s + 1;
			break;
		}
		if (*s == '[' && (s[1] == '.' || s[1] == '=')) return UNSUPPORTED_COLLATION~;

		int len = 0;
		int min = decode_utf8(s, &len);
		int max = min;
		int class = 0;

		if (*s == '[' && s[1] == ':')
		{
			s += 2;
			char[32] tmp;
			int len_name = 0;
			while (*s && *s != ':' && len_name < 30) { tmp[len_name++] = *s++; }
			if (*s != ':' || s[1] != ']') return INVALID_CHAR_CLASS~;
			tmp[len_name] = 0;
			class = tre_ctype((ZString)&tmp[0]);
			if (!class) return INVALID_CHAR_CLASS~;
			s += 2;
			min = 0;
			max = CHAR_MAX_CODEPOINT;
		}
		else
		{
			s += len;
			if (*s == '-' && s[1] != ']')
			{
				s++;
				if (!*s) return UNCLOSED_BRACKET~;
				int len_max = 0;
				max = decode_utf8(s, &len_max);
				if (min > max) return INVALID_CHAR_RANGE~;
				s += len_max;
			}
		}

		if (class != 0 && negate)
		{
			if (neg_len >= 64) return PATTERN_TOO_COMPLEX~;
			neg_classes[neg_len++] = class;
		}
		else
		{
			if (ls_len >= 256) return PATTERN_TOO_COMPLEX~;
			ls[ls_len] = {
				.code_min = min,
				.code_max = max,
				.class = class,
				.neg_classes = null,
				.position = -1
			};
			ls_len++;

			if ((ctx.cflags & IGNORE_CASE) && class == 0)
			{
				if (add_icase_literals(&ls[0], &ls_len, min, max) < 0) return PATTERN_TOO_COMPLEX~;
			}
		}
	}

	int[] nc = {};
	if (negate)
	{
		if (ctx.cflags & NEWLINE)
		{
			if (ls_len >= 256) return PATTERN_TOO_COMPLEX~;
			ls[ls_len] = {
				.code_min = '\n',
				.code_max = '\n',
				.class = 0,
				.neg_classes = null,
				.position = -1
			};
			ls_len++;
		}
		for (int i = 0; i < ls_len - 1; i++)
		{
			for (int j = i + 1; j < ls_len; j++)
			{
				if (ls[i].code_min > ls[j].code_min)
				{
					Literal tmp = ls[i];
					ls[i] = ls[j];
					ls[j] = tmp;
				}
			}
		}
		if (ls_len >= 256) return PATTERN_TOO_COMPLEX~;
		ls[ls_len] = {
			.code_min = CHAR_MAX_CODEPOINT + 1,
			.code_max = CHAR_MAX_CODEPOINT + 1,
			.class = 0,
			.neg_classes = null,
			.position = -1
		};
		ls_len++;
		if (neg_len > 0)
		{
			nc = alloc::new_array_try(ctx.mem, int, (sz)(neg_len + 1))!;
			nc[0 : neg_len] = neg_classes[0 : neg_len];
			nc[neg_len] = 0;
		}
	}

	AstNode* node = null;
	int negmin, negmax;

	for (int i = 0; i < ls_len; i++)
	{
		int min = ls[i].code_min;
		int max = ls[i].code_max;
		int class = ls[i].class;

		if (negate)
		{
			if (min <= negmin)
			{
				if (max + 1 > negmin) negmin = max + 1;
				continue;
			}
			negmax = min - 1;
			min = negmin;
			max = negmax;
			negmin = ls[i].code_max + 1;
			class = 0;
		}

		Literal* lit = alloc::new_try(ctx.mem, Literal, {
			.code_min = min,
			.code_max = max,
			.position = ctx.position,
			.class = class,
			.neg_classes = nc
		})!;

		AstNode* n = ast_new_node(ctx.mem, LITERAL, lit)!;
		node = ast_new_union(ctx.mem, node, n)!;
	}

	ctx.position++;
	ctx.node = node;
}

fn AstNode*? make_literal(ParseCtx* ctx, int wc) @local
{
	char c = (char)wc;

	if ((ctx.cflags & IGNORE_CASE) && (ascii::@is_lower(c) || ascii::@is_upper(c)))
	{
		int u = ascii::@to_upper(c);
		int l = ascii::@to_lower(c);

		AstNode* t1 = ast_new_literal(ctx.mem, u, u, ctx.position)!;
		AstNode* t2 = ast_new_literal(ctx.mem, l, l, ctx.position)!;
		return ast_new_union(ctx.mem, t1, t2);
	}
	return ast_new_literal(ctx.mem, wc, wc, ctx.position);
}

// s is current position in pattern; updates ctx.cursor after consuming an atom.
fn void? parse_atom(ParseCtx* ctx, char* s) @local
{
	bool ere = (bool)(ctx.cflags & EXTENDED);
	AstNode* node = null;

	switch (*s)
	{
		case '[':
			return parse_bracket(ctx, s + 1)!;

		case '\\':
		{
			ZString p = tre_expand_macro(s[1]);
			if (p != null)
			{
				parse_atom(ctx, p)!;
				ctx.cursor = s + 2;
				return;
			}
			char* nx = s + 1;
			if (!*nx) return TRAILING_BACKSLASH~;

			switch (*nx)
			{
				case 'b':
					node = ast_new_literal(ctx.mem, ASSERTION, ASSERT_AT_WB, -1)!;
					ctx.cursor = nx + 1;
				case 'B':
					node = ast_new_literal(ctx.mem, ASSERTION, ASSERT_AT_WB_NEG, -1)!;
					ctx.cursor = nx + 1;
				case '<':
					node = ast_new_literal(ctx.mem, ASSERTION, ASSERT_AT_BOW, -1)!;
					ctx.cursor = nx + 1;
				case '>':
					node = ast_new_literal(ctx.mem, ASSERTION, ASSERT_AT_EOW, -1)!;
					ctx.cursor = nx + 1;
				case 'x':
				{
					char* p2 = nx + 1;
					int v = 0;
					int len = 2;
					if (*p2 == '{') { len = 8; p2++; }
					for (int i = 0; i < len && v < 0x110000; i++)
					{
						int c = hexval(*p2);
						if (c < 0) break;
						v = 16 * v + c;
						p2++;
					}
					if (len == 8)
					{
						if (*p2 != '}') return UNCLOSED_HEX_ESCAPE~;
						p2++;
					}
					node = ast_new_literal(ctx.mem, v, v, ctx.position++)!;
					ctx.cursor = p2;
				}
				case '{':
				case '+':
				case '?':
					if (!ere)
					{
						return INVALID_REPETITION~;
					}
					node = make_literal(ctx, *nx)!;
					ctx.position++;
					ctx.cursor = nx + 1;
				case '|':
					if (!ere)
					{
						node = ast_new_literal(ctx.mem, EMPTY, -1, -1)!;
						ctx.cursor = s;
					}
					else
					{
						node = make_literal(ctx, '|')!;
						ctx.position++;
						ctx.cursor = nx + 1;
					}
				default:
					if (!ere && *nx >= '1' && *nx <= '9')
					{
						int val = *nx - '0';
						if (!(ctx.backref_ok & (1 << val))) return INVALID_BACKREF~;
						node = ast_new_literal(ctx.mem, BACKREF, val, ctx.position++)!;
						if (val > ctx.max_backref) ctx.max_backref = val;
						ctx.cursor = nx + 1;
					}
					else
					{
						int len = 0;
						int wc = decode_utf8(nx, &len);
						node = make_literal(ctx, wc)!;
						ctx.position++;
						ctx.cursor = nx + len;
					}
			}
		}

		case '.':
			if (ctx.cflags & NEWLINE)
			{
				AstNode* t1 = ast_new_literal(ctx.mem, 0, '\n' - 1, ctx.position++)!;
				AstNode* t2 = ast_new_literal(ctx.mem, '\n' + 1, CHAR_MAX_CODEPOINT, ctx.position++)!;
				node = ast_new_union(ctx.mem, t1, t2)!;
			}
			else
			{
				node = ast_new_literal(ctx.mem, 0, CHAR_MAX_CODEPOINT, ctx.position++)!;
			}
			ctx.cursor = s + 1;

		case '^':
			if (!ere && s != ctx.start)
			{
				node = make_literal(ctx, '^')!;
				ctx.position++;
			}
			else
			{
				node = ast_new_literal(ctx.mem, ASSERTION, ASSERT_AT_BOL, -1)!;
			}
			ctx.cursor = s + 1;

		case '$':
			if (!ere && s[1] && (s[1] != '\\' || (s[2] != ')' && s[2] != '|')))
			{
				node = make_literal(ctx, '$')!;
				ctx.position++;
			}
			else
			{
				node = ast_new_literal(ctx.mem, ASSERTION, ASSERT_AT_EOL, -1)!;
			}
			ctx.cursor = s + 1;

		case '*':
		case '{':
		case '+':
		case '?':
			if (ere) return INVALID_REPETITION~;
			node = make_literal(ctx, *s)!;
			ctx.position++;
			ctx.cursor = s + 1;

		case '|':
			if (!ere)
			{
				node = make_literal(ctx, '|')!;
				ctx.position++;
				ctx.cursor = s + 1;
			}
			else
			{
				node = ast_new_literal(ctx.mem, EMPTY, -1, -1)!;
				ctx.cursor = s;
			}

		case '\0':
			node = ast_new_literal(ctx.mem, EMPTY, -1, -1)!;
			ctx.cursor = s;

		default:
			int len = 0;
			int wc = decode_utf8(s, &len);
			node = make_literal(ctx, wc)!;
			ctx.position++;
			ctx.cursor = s + len;
	}

	ctx.node = node;
}

fn void? marksub(ParseCtx* ctx, AstNode* node, int subid) @local
{
	if (node.submatch_id >= 0)
	{
		AstNode* n = ast_new_literal(ctx.mem, EMPTY, -1, -1)!;
		n = ast_new_catenation(ctx.mem, n, node)!;
		n.num_submatches = node.num_submatches;
		node = n;
	}
	node.submatch_id = subid;
	node.num_submatches++;
	ctx.node = node;
	// POSIX BRE backreferences only support \1-\9; tracking >= 10 is unnecessary.
	if (subid < 10) ctx.backref_ok |= 1 << subid;
}

fn char* parse_dup_count(char* s, int* n) @local
{
	*n = -1;
	if (!ascii::@is_digit(*s)) return s;
	*n = 0;
	for (;;)
	{
		*n = 10 * *n + (*s - '0');
		s++;
		if (!ascii::@is_digit(*s) || *n > RE_DUP_MAX) break;
	}
	return s;
}

fn char*? parse_dup(char* s, bool ere, int* pmin, int* pmax) @local
{
	int min, max;
	s = parse_dup_count(s, &min);
	if (*s == ',')
	{
		s = parse_dup_count(s + 1, &max);
	}
	else
	{
		max = min;
	}

	if ((max < min && max >= 0) || max > RE_DUP_MAX || min > RE_DUP_MAX || min < 0) return INVALID_INTERVAL~;
	if (!ere) { if (*s++ != '\\') return INVALID_INTERVAL~; }
	if (*s++ != '}') return INVALID_INTERVAL~;
	*pmin = min;
	*pmax = max;
	return s;
}

// Iterative main parse loop; depth tracks group nesting via ctx.stack.
fn void? tre_parse(ParseCtx* ctx) @local
{
	bool ere = (bool)(ctx.cflags & EXTENDED);
	AstNode* nbranch = null;
	AstNode* nunion = null;
	char* s = ctx.start;
	int subid = 0;
	int depth = 0;
	Stack* stack = ctx.stack;

	stack_push_int(stack, subid++)!;
	// have_atom skips parse_atom to enter quantifier parsing directly after a closed group.
	bool have_atom = false;

	for (;;)
	{
		if (!have_atom)
		{
			if ((!ere && *s == '\\' && s[1] == '(') || (ere && *s == '('))
			{
				stack_push_ptr(stack, nunion)!;
				stack_push_ptr(stack, nbranch)!;
				stack_push_int(stack, subid++)!;
				s++;
				if (!ere) s++;
				depth++;
				nbranch = nunion = null;
				ctx.start = s;
				continue;
			}

			if ((!ere && *s == '\\' && s[1] == ')') || (ere && *s == ')' && depth > 0))
			{
				ctx.node = ast_new_literal(ctx.mem, EMPTY, -1, -1)!;
				// Closing delimiter is not advanced here; consumed in alternation/closing below.
			}
			else
			{
				parse_atom(ctx, s)!;
				s = ctx.cursor;
			}
		}
		have_atom = false;

		for (;;)
		{
			int min, max;
			if (*s != '\\' && *s != '*')
			{
				if (!ere) break;
				if (*s != '+' && *s != '?' && *s != '{') break;
			}
			if (*s == '\\' && ere) break;
			if (*s == '\\' && s[1] != '+' && s[1] != '?' && s[1] != '{') break;
			if (*s == '\\') s++;
			if (!ere && s == ctx.start + 1 && s[-1] == '^') break;

			if (*s == '{')
			{
				s = parse_dup(s + 1, ere, &min, &max)!;
			}
			else
			{
				min = 0; max = -1;
				if (*s == '+') min = 1;
				if (*s == '?') max = 1;
				s++;
			}
			if (max == 0)
			{
				ctx.node = ast_new_literal(ctx.mem, EMPTY, -1, -1)!;
			}
			else
			{
				ctx.node = ast_new_iter(ctx.mem, ctx.node, min, max, false)!;
			}
		}

		nbranch = ast_new_catenation(ctx.mem, nbranch, ctx.node)!;

		if ((ere && *s == '|') ||
			(ere && *s == ')' && depth > 0) ||
			(!ere && *s == '\\' && s[1] == ')') ||
			(!ere && *s == '\\' && s[1] == '|') ||
			!*s)
		{
			int c = *s;
			nunion = ast_new_union(ctx.mem, nunion, nbranch)!;
			nbranch = null;

			if (c == '\\' && s[1] == '|')
			{
				s += 2;
				ctx.start = s;
			}
			else if (c == '|')
			{
				s++;
				ctx.start = s;
			}
			else
			{
				// Group close or end of pattern.
				switch (c)
				{
					case '\\':
						if (depth == 0) return UNBALANCED_PAREN~;
						s += 2;
					case ')':
						s++;
				}
				depth--;

				marksub(ctx, nunion, stack_pop_int(stack))!;

				if (!c && depth < 0)
				{
					ctx.submatch_id = subid;
					ctx.cursor = s;
					return;
				}
				if (!c || depth < 0) return UNBALANCED_PAREN~;

				nbranch = stack_pop_ptr(stack);
				nunion = stack_pop_ptr(stack);
				have_atom = true;
			}
		}
	}
}

fn void? tre_add_tag_left(Allocator arena, AstNode* node, TagId tag_id) @local => tre_add_tag{true}(arena, node, tag_id);
fn void? tre_add_tag_right(Allocator arena, AstNode* node, TagId tag_id) @local => tre_add_tag{false}(arena, node, tag_id);

fn void? tre_add_tag(Allocator arena, AstNode* node, TagId tag_id) <TAG_LEFT> @local
{
	AstNode* tag_node = ast_new_literal(arena, TAG, tag_id, -1)!;

	AstNode* other_node = alloc::new_try(arena, AstNode)!;
	*other_node = *node;

	Catenation* c;
	if (TAG_LEFT)
	{
		c = alloc::new_try(arena, Catenation, { .left = tag_node, .right = other_node })!;
	}
	else
	{
		c = alloc::new_try(arena, Catenation, { .left = other_node, .right = tag_node })!;
	}

	node.obj = c;
	node.type = CATENATION;
}

fn void tre_purge_regset(int* regset, Tnfa* tnfa, TagId tag) @local
{
	for (int i = 0; regset[i] >= 0; i++)
	{
		int id = regset[i] / 2;
		bool start = (regset[i] % 2 == 0);
		if (tnfa)
		{
			if (start) { tnfa.submatch_data[id].so_tag = tag; }
			else       { tnfa.submatch_data[id].eo_tag = tag; }
		}
	}
	regset[0] = -1;
}

constset AddTagsSymbol : inline int @local
{
	RECURSE,
	AFTER_ITERATION,
	AFTER_UNION_LEFT,
	AFTER_UNION_RIGHT,
	AFTER_CAT_LEFT,
	AFTER_CAT_RIGHT,
	SET_SUBMATCH_END
}

fn void tre_add_minimal_tag(Tnfa* tnfa, TagId tag, int* minimal_tag, int* num_minimals) @local
{
	if (*minimal_tag >= 0)
	{
		int i;
		for (i = 0; tnfa.minimal_tags[i] >= 0; i++);
		tnfa.minimal_tags[i] = tag;
		tnfa.minimal_tags[i + 1] = *minimal_tag;
		tnfa.minimal_tags[i + 2] = -1;
		*minimal_tag = -1;
		(*num_minimals)++;
	}
}

fn void? tre_add_tags(Allocator arena, Stack* stack, AstNode* tree, Tnfa* tnfa) @local
{
	int bottom = stack.count;
	bool first_pass = (arena == null || tnfa == null);

	int[512] regset_buf;
	int* regset = &regset_buf[0];
	int[256] parents_buf;
	int* parents = &parents_buf[0];

	regset[0] = -1;
	parents[0] = -1;

	int num_tags = 0;
	int num_minimals = 0;
	TagId tag = 0;
	TagId next_tag = 1;
	int minimal_tag = -1;
	int direction = TRE_TAG_MINIMIZE;
	AstNode* node = null;

	if (!first_pass)
	{
		tnfa.end_tag = 0;
		tnfa.minimal_tags[0] = -1;
	}

	stack_push_ptr(stack, tree)!;
	stack_push_int(stack, AddTagsSymbol.RECURSE)!;

	while (stack.count > bottom)
	{
		AddTagsSymbol symbol = (AddTagsSymbol)stack_pop_int(stack);

		switch (symbol)
		{
			case SET_SUBMATCH_END:
			{
				int id = stack_pop_int(stack);
				int i;
				for (i = 0; regset[i] >= 0; i++);
				regset[i] = id * 2 + 1;
				regset[i + 1] = -1;
				for (i = 0; parents[i] >= 0; i++);
				parents[i - 1] = -1;
			}

			case RECURSE:
			{
				node = stack_pop_ptr(stack);
				if (node.submatch_id >= 0)
				{
					int id = node.submatch_id;
					int i;
					for (i = 0; regset[i] >= 0; i++);
					regset[i] = id * 2;
					regset[i + 1] = -1;

					if (!first_pass)
					{
						for (i = 0; parents[i] >= 0; i++);
						tnfa.submatch_data[id].parents = null;
						if (i > 0)
						{
							int[] pbuf = alloc::new_array_try(tnfa.allocator, int, (sz)(i + 1))!;
							tnfa.submatch_data[id].parents = pbuf;
							mem::copy(pbuf, parents, i * int::size);
							pbuf[i] = -1;
						}
					}

					stack_push_int(stack, node.submatch_id)!;
					stack_push_int(stack, AddTagsSymbol.SET_SUBMATCH_END)!;
				}

				switch (node.type)
				{
					case LITERAL:
					{
						Literal* lit = node.obj;
						if (lit.code_min >= 0 || lit.code_min == EMPTY || lit.code_min == ASSERTION || lit.code_min == TAG || lit.code_min == BACKREF)
						{
							if (!(lit.code_min < 0) || lit.code_min == BACKREF)
							{
								if (regset[0] >= 0)
								{
									if (!first_pass)
									{
										tre_add_tag_left(arena, node, tag)!;
										tnfa.tag_directions[tag] = direction;
										tre_add_minimal_tag(tnfa, tag, &minimal_tag, &num_minimals);
										tre_purge_regset(regset, tnfa, tag);
									}
									else
									{
										node.num_tags = 1;
									}
									regset[0] = -1;
									tag = next_tag;
									num_tags++;
									next_tag++;
								}
							}
						}
					}

					case CATENATION:
					{
						Catenation* cat = node.obj;
						AstNode* left = cat.left;
						AstNode* right = cat.right;
						int reserved_tag = -1;

						stack_push_ptr(stack, node)!;
						stack_push_int(stack, AddTagsSymbol.AFTER_CAT_RIGHT)!;

						stack_push_ptr(stack, right)!;
						stack_push_int(stack, AddTagsSymbol.RECURSE)!;

						stack_push_int(stack, next_tag + left.num_tags)!;
						if (left.num_tags > 0 && right.num_tags > 0)
						{
							reserved_tag = next_tag;
							next_tag++;
						}
						stack_push_int(stack, reserved_tag)!;
						stack_push_int(stack, AddTagsSymbol.AFTER_CAT_LEFT)!;

						stack_push_ptr(stack, left)!;
						stack_push_int(stack, AddTagsSymbol.RECURSE)!;
					}

					case ITERATION:
					{
						Iteration* iter = node.obj;
						if (first_pass)
						{
							stack_push_int(stack, (regset[0] >= 0 || iter.minimal) ? 1 : 0)!;
						}
						else
						{
							stack_push_int(stack, tag)!;
							stack_push_int(stack, iter.minimal ? 1 : 0)!;
						}
						stack_push_ptr(stack, node)!;
						stack_push_int(stack, AddTagsSymbol.AFTER_ITERATION)!;

						stack_push_ptr(stack, iter.arg)!;
						stack_push_int(stack, AddTagsSymbol.RECURSE)!;

						if (regset[0] >= 0 || iter.minimal)
						{
							if (!first_pass)
							{
								tre_add_tag_left(arena, node, tag)!;
								if (iter.minimal) { tnfa.tag_directions[tag] = TRE_TAG_MAXIMIZE; }
								else { tnfa.tag_directions[tag] = direction; }
								tre_add_minimal_tag(tnfa, tag, &minimal_tag, &num_minimals);
								tre_purge_regset(regset, tnfa, tag);
							}
							else
							{
								node.num_tags = 1;
							}
							regset[0] = -1;
							tag = next_tag;
							num_tags++;
							next_tag++;
						}
						direction = TRE_TAG_MINIMIZE;
					}

					case UNION:
					{
						Union* uni = node.obj;
						AstNode* left = uni.left;
						AstNode* right = uni.right;
						TagId left_tag;
						TagId right_tag;

						if (regset[0] >= 0)
						{
							left_tag = next_tag;
							right_tag = next_tag + 1;
						}
						else
						{
							left_tag = tag;
							right_tag = next_tag;
						}

						stack_push_int(stack, right_tag)!;
						stack_push_int(stack, left_tag)!;
						stack_push_ptr(stack, regset)!;
						stack_push_int(stack, (regset[0] >= 0) ? 1 : 0)!;
						stack_push_ptr(stack, node)!;
						stack_push_ptr(stack, right)!;
						stack_push_ptr(stack, left)!;
						stack_push_int(stack, AddTagsSymbol.AFTER_UNION_RIGHT)!;

						stack_push_ptr(stack, right)!;
						stack_push_int(stack, AddTagsSymbol.RECURSE)!;

						stack_push_int(stack, AddTagsSymbol.AFTER_UNION_LEFT)!;

						stack_push_ptr(stack, left)!;
						stack_push_int(stack, AddTagsSymbol.RECURSE)!;

						if (regset[0] >= 0)
						{
							if (!first_pass)
							{
								tre_add_tag_left(arena, node, tag)!;
								tnfa.tag_directions[tag] = direction;
								tre_add_minimal_tag(tnfa, tag, &minimal_tag, &num_minimals);
								tre_purge_regset(regset, tnfa, tag);
							}
							else
							{
								node.num_tags = 1;
							}
							regset[0] = -1;
							tag = next_tag;
							num_tags++;
							next_tag++;
						}

						if (node.num_submatches > 0)
						{
							next_tag++;
							tag = next_tag;
							next_tag++;
						}
					}
				}

				if (node.submatch_id >= 0)
				{
					int i;
					for (i = 0; parents[i] >= 0; i++);
					parents[i] = node.submatch_id;
					parents[i + 1] = -1;
				}
			}

			case AFTER_ITERATION:
			{
				int minimal = 0;
				TagId enter_tag = 0;
				node = stack_pop_ptr(stack);
				if (first_pass)
				{
					Iteration* iter = node.obj;
					node.num_tags = iter.arg.num_tags + stack_pop_int(stack);
					minimal_tag = -1;
				}
				else
				{
					minimal = stack_pop_int(stack);
					enter_tag = (TagId)stack_pop_int(stack);
					if (minimal != 0) minimal_tag = enter_tag;
				}

				if (!first_pass)
				{
					if (minimal != 0) { direction = TRE_TAG_MINIMIZE; }
					else { direction = TRE_TAG_MAXIMIZE; }
				}
			}

			case AFTER_CAT_LEFT:
			{
				TagId new_tag = (TagId)stack_pop_int(stack);
				next_tag = (TagId)stack_pop_int(stack);
				if (new_tag >= 0) tag = new_tag;
			}

			case AFTER_CAT_RIGHT:
			{
				node = stack_pop_ptr(stack);
				if (first_pass)
				{
					Catenation* cat = node.obj;
					node.num_tags = cat.left.num_tags + cat.right.num_tags;
				}
			}

			case AFTER_UNION_LEFT:
			{
				while (regset[0] >= 0) regset++;
			}

			case AFTER_UNION_RIGHT:
			{
				int added_tags = 0;
				AstNode* left = stack_pop_ptr(stack);
				AstNode* right = stack_pop_ptr(stack);
				node = stack_pop_ptr(stack);
				added_tags = stack_pop_int(stack);
				if (first_pass)
				{
					Union* uni = node.obj;
					node.num_tags = uni.left.num_tags + uni.right.num_tags + added_tags + ((node.num_submatches > 0) ? 2 : 0);
				}
				regset = stack_pop_ptr(stack);
				TagId tag_left = (TagId)stack_pop_int(stack);
				TagId tag_right = (TagId)stack_pop_int(stack);
				if (node.num_submatches > 0)
				{
					if (!first_pass)
					{
						tre_add_tag_right(arena, left, tag_left)!;
						tre_add_tag_right(arena, right, tag_right)!;
						tnfa.tag_directions[tag_left] = TRE_TAG_MAXIMIZE;
						tnfa.tag_directions[tag_right] = TRE_TAG_MAXIMIZE;
					}
					num_tags += 2;
				}
				direction = TRE_TAG_MAXIMIZE;
			}
		}
	}

	if (!first_pass)
	{
		tre_purge_regset(regset, tnfa, tag);
	}

	tre_add_minimal_tag(tnfa, tag, &minimal_tag, &num_minimals);

	if (first_pass)
	{
		tree.num_tags = num_tags;
	}
	else
	{
		tnfa.end_tag = num_tags;
		tnfa.num_tags = num_tags;
		tnfa.num_minimals = num_minimals;
	}
}

fn PosAndTags*? tre_set_empty(Allocator arena) @local
{
	PosAndTags[] buf = alloc::new_array_try(arena, PosAndTags, 2)!;
	buf[0] = { .position = -1 };
	return buf;
}

fn PosAndTags*? tre_set_one(Allocator arena, StateId position, int code_min, int code_max, int class, int* neg_classes, int backref) @local
{
	PosAndTags[] buf = alloc::new_array_try(arena, PosAndTags, 2)!;

	buf[0] = {
		.position = position,
		.code_min = code_min,
		.code_max = code_max,
		.class = class,
		.neg_classes = neg_classes,
		.backref = backref
	};
	buf[1] = { .position = -1 };
	return buf;
}

fn PosAndTags*? tre_set_union(Allocator arena, PosAndTags* set1, PosAndTags* set2, TagId* tags, int assertions) @local
{
	int s1 = 0;
	int s2 = 0;
	if (set1) for (s1 = 0; set1[s1].position >= 0; s1++);
	if (set2) for (s2 = 0; set2[s2].position >= 0; s2++);

	PosAndTags[] set_buf = alloc::new_array_try(arena, PosAndTags, (sz)(s1 + s2 + 1))!;
	PosAndTags* new_set = set_buf;

	int i;
	for (i = 0; i < s1; i++)
	{
		new_set[i] = set1[i];
		new_set[i].assertions |= assertions;
		if (tags && tags[0] >= 0)
		{
			int num_tags = 0;
			if (set1[i].tags) for (num_tags = 0; set1[i].tags[num_tags] >= 0; num_tags++);
			int add_tags = 0;
			for (add_tags = 0; tags[add_tags] >= 0; add_tags++);

			TagId[] tag_buf = alloc::new_array_try(arena, TagId, (sz)(num_tags + add_tags + 1))!;
			TagId* new_tags = tag_buf;

			mem::copy(new_tags, tags, add_tags * TagId::size);
			mem::copy(&new_tags[add_tags], set1[i].tags, num_tags * TagId::size);
			new_tags[add_tags + num_tags] = -1;

			new_set[i].tags = new_tags;
		}
	}

	for (i = 0; i < s2; i++)
	{
		new_set[s1 + i] = set2[i];
	}
	new_set[s1 + s2] = { .position = -1 };
	return new_set;
}

constset NflSymbol : inline int @local
{
	RECURSE,
	POST_UNION,
	POST_CATENATION,
	POST_ITERATION
}

fn void? tre_match_empty(Stack* stack, AstNode* node, TagId* tags, int* assertions, int* num_tags_seen) @local
{
	if (num_tags_seen) *num_tags_seen = 0;

	int bottom = stack.count;
	stack_push_ptr(stack, node)!;

	while (stack.count > bottom)
	{
		node = stack_pop_ptr(stack);

		switch (node.type)
		{
			case LITERAL:
			{
				Literal* lit = node.obj;
				if (lit.code_min == TAG)
				{
					if (lit.code_max >= 0)
					{
						if (tags)
						{
							int i = 0;
							for (i = 0; tags[i] >= 0; i++)
							{
								if (tags[i] == lit.code_max) break;
							}
							if (tags[i] < 0)
							{
								tags[i] = (TagId)lit.code_max;
								tags[i + 1] = -1;
							}
						}
						if (num_tags_seen) (*num_tags_seen)++;
					}
				}
				else if (lit.code_min == ASSERTION)
				{
					if (assertions) *assertions |= (int)lit.code_max;
				}
			}

			case UNION:
			{
				Union* uni = node.obj;
				if (uni.left.nullable) { stack_push_ptr(stack, uni.left)!; }
				else if (uni.right.nullable) { stack_push_ptr(stack, uni.right)!; }
			}

			case CATENATION:
			{
				Catenation* cat = node.obj;
				stack_push_ptr(stack, cat.right)!;
				stack_push_ptr(stack, cat.left)!;
			}

			case ITERATION:
			{
				Iteration* iter = node.obj;
				if (iter.arg.nullable) stack_push_ptr(stack, iter.arg)!;
			}
		}
	}
}

fn void? tre_compute_nfl(Allocator arena, Stack* stack, AstNode* tree) @local
{
	int bottom = stack.count;
	stack_push_ptr(stack, tree)!;
	stack_push_int(stack, NflSymbol.RECURSE)!;

	while (stack.count > bottom)
	{
		NflSymbol symbol = (NflSymbol)stack_pop_int(stack);
		AstNode* node = stack_pop_ptr(stack);

		switch (symbol)
		{
			case RECURSE:
				switch (node.type)
				{
					case LITERAL:
					{
						Literal* lit = node.obj;
						if (lit.code_min == BACKREF)
						{
							node.nullable = false;
							node.firstpos = tre_set_one(arena, lit.position, 0, CHAR_MAX_CODEPOINT, 0, null, -1)!;
							node.lastpos = tre_set_one(arena, lit.position, 0, CHAR_MAX_CODEPOINT, 0, null, (int)lit.code_max)!;
						}
						else if (lit.code_min < 0)
						{
							node.nullable = true;
							node.firstpos = tre_set_empty(arena)!;
							node.lastpos = tre_set_empty(arena)!;
						}
						else
						{
							node.nullable = false;
							node.firstpos = tre_set_one(arena, lit.position, lit.code_min, lit.code_max, lit.class, lit.neg_classes, -1)!;
							node.lastpos = tre_set_one(arena, lit.position, lit.code_min, lit.code_max, lit.class, lit.neg_classes, -1)!;
						}
					}

					case UNION:
					{
						Union* uni = node.obj;
						stack_push_ptr(stack, node)!;
						stack_push_int(stack, NflSymbol.POST_UNION)!;
						stack_push_ptr(stack, uni.right)!;
						stack_push_int(stack, NflSymbol.RECURSE)!;
						stack_push_ptr(stack, uni.left)!;
						stack_push_int(stack, NflSymbol.RECURSE)!;
					}

					case CATENATION:
					{
						Catenation* cat = node.obj;
						stack_push_ptr(stack, node)!;
						stack_push_int(stack, NflSymbol.POST_CATENATION)!;
						stack_push_ptr(stack, cat.right)!;
						stack_push_int(stack, NflSymbol.RECURSE)!;
						stack_push_ptr(stack, cat.left)!;
						stack_push_int(stack, NflSymbol.RECURSE)!;
					}

					case ITERATION:
					{
						Iteration* iter = node.obj;
						stack_push_ptr(stack, node)!;
						stack_push_int(stack, NflSymbol.POST_ITERATION)!;
						stack_push_ptr(stack, iter.arg)!;
						stack_push_int(stack, NflSymbol.RECURSE)!;
					}
				}

			case POST_UNION:
			{
				Union* uni = node.obj;
				node.nullable = uni.left.nullable || uni.right.nullable;
				node.firstpos = tre_set_union(arena, uni.left.firstpos, uni.right.firstpos, null, 0)!;
				node.lastpos = tre_set_union(arena, uni.left.lastpos, uni.right.lastpos, null, 0)!;
			}

			case POST_ITERATION:
			{
				Iteration* iter = node.obj;
				node.nullable = iter.min == 0 || iter.arg.nullable;
				node.firstpos = iter.arg.firstpos;
				node.lastpos = iter.arg.lastpos;
			}

			case POST_CATENATION:
			{
				Catenation* cat = node.obj;
				node.nullable = cat.left.nullable && cat.right.nullable;

				if (cat.left.nullable)
				{
					int assertions = 0;
					TagId[32] tags;
					tags[0] = -1;
					tre_match_empty(stack, cat.left, &tags[0], &assertions, null)!;
					node.firstpos = tre_set_union(arena, cat.right.firstpos, cat.left.firstpos, &tags[0], assertions)!;
				}
				else
				{
					node.firstpos = cat.left.firstpos;
				}

				if (cat.right.nullable)
				{
					int assertions = 0;
					TagId[32] tags;
					tags[0] = -1;
					tre_match_empty(stack, cat.right, &tags[0], &assertions, null)!;
					node.lastpos = tre_set_union(arena, cat.left.lastpos, cat.right.lastpos, &tags[0], assertions)!;
				}
				else
				{
					node.lastpos = cat.right.lastpos;
				}
			}
		}
	}
}

fn void? tre_make_trans(Allocator allocator, PosAndTags* p1, PosAndTags* p2, TnfaTransition* transitions, int* counts, int* offs) @local
{
	PosAndTags* orig_p2 = p2;

	if (transitions)
	{
		while (p1.position >= 0)
		{
			p2 = orig_p2;
			int prev_p2_pos = -1;
			while (p2.position >= 0)
			{
				if (p2.position == prev_p2_pos)
				{
					p2++;
					continue;
				}
				prev_p2_pos = p2.position;

				TnfaTransition* trans = &transitions[offs[p1.position]];
				while (trans.state) trans++;

				if (trans.state == null) (trans + 1).state = null;

				trans.code_min = p1.code_min;
				trans.code_max = p1.code_max;
				trans.state = &transitions[offs[p2.position]];
				trans.state_id = p2.position;
				trans.assertions = p1.assertions | p2.assertions;

				if (p1.backref >= 0)
				{
					trans.u_class_or_backref = p1.backref;
					trans.assertions |= ASSERT_BACKREF;
				}
				if (p1.class != 0)
				{
					trans.u_class_or_backref = p1.class;
					trans.assertions |= ASSERT_CHAR_CLASS;
				}
				if (p1.neg_classes != null)
				{
					int size = 0;
					while (p1.neg_classes[size] != 0) size++;
					int[] nc_buf = alloc::new_array_try(allocator, int, (sz)(size + 1))!;
					trans.neg_classes = nc_buf;
					mem::copy(trans.neg_classes, p1.neg_classes, (sz)(size + 1) * int::size);
					trans.assertions |= ASSERT_CHAR_CLASS_NEG;
				}

				int num_p1_tags = 0;
				if (p1.tags) while (p1.tags[num_p1_tags] >= 0) num_p1_tags++;
				int num_p2_tags = 0;
				if (p2.tags) while (p2.tags[num_p2_tags] >= 0) num_p2_tags++;

				if (num_p1_tags + num_p2_tags > 0)
				{
					TagId[] tag_buf = alloc::new_array_try(allocator, TagId, (sz)(num_p1_tags + num_p2_tags + 1))!;
					trans.tags = tag_buf;

					if (p1.tags)
					{
						mem::copy(trans.tags, p1.tags, num_p1_tags * int::size);
					}

					int total_tags = num_p1_tags;
					if (p2.tags)
					{
						for (int t2 = 0; t2 < num_p2_tags; t2++)
						{
							bool dup = false;
							for (int t1 = 0; t1 < num_p1_tags; t1++)
							{
								if (trans.tags[t1] == p2.tags[t2])
								{
									dup = true;
									break;
								}
							}
							if (!dup)
							{
								trans.tags[total_tags++] = p2.tags[t2];
							}
						}
					}
					trans.tags[total_tags] = -1;
				}
				p2++;
			}
			p1++;
		}
	}
	else
	{
		int p2_count = 0;
		int prev_p2_pos = -1;
		while (p2.position >= 0)
		{
			if (p2.position != prev_p2_pos)
			{
				prev_p2_pos = p2.position;
				p2_count++;
			}
			p2++;
		}

		while (p1.position >= 0)
		{
			counts[p1.position] = counts[p1.position].overflow_add(p2_count) ?? PATTERN_TOO_COMPLEX~!;
			p1++;
		}
	}
}

fn void? tre_ast_to_tnfa(Allocator allocator, AstNode* node, TnfaTransition* transitions, int* counts, int* offs) @local
{
	switch (node.type)
	{
		case UNION:
		{
			Union* uni = node.obj;
			tre_ast_to_tnfa(allocator, uni.left, transitions, counts, offs)!;
			tre_ast_to_tnfa(allocator, uni.right, transitions, counts, offs)!;
		}

		case CATENATION:
		{
			Catenation* cat = node.obj;
			tre_make_trans(allocator, cat.left.lastpos, cat.right.firstpos, transitions, counts, offs)!;
			tre_ast_to_tnfa(allocator, cat.left, transitions, counts, offs)!;
			tre_ast_to_tnfa(allocator, cat.right, transitions, counts, offs)!;
		}

		case ITERATION:
		{
			Iteration* iter = node.obj;
			if (iter.max == -1 || iter.max > 1)
			{
				tre_make_trans(allocator, iter.arg.lastpos, iter.arg.firstpos, transitions, counts, offs)!;
			}
			tre_ast_to_tnfa(allocator, iter.arg, transitions, counts, offs)!;
		}

		case LITERAL:
			break;
	}
}

enum CopyastSymbol @local
{
	COPY_SET_RESULT_PTR,
	COPY_RECURSE
}

enum ExpandAstSymbol @local
{
	EXPAND_RECURSE,
	EXPAND_AFTER_ITER
}

fn bool is_special(Literal* lit) @local => lit.code_min < 0;
fn bool is_backref(Literal* lit) @local => lit.code_min == BACKREF;
fn bool is_tag(Literal* lit) @local => lit.code_min == TAG;

fn void? tre_copy_ast(Allocator allocator, Stack* stack, AstNode* ast, int flags, StateId* pos_add, int* tag_directions, AstNode** copy, StateId* max_pos) @local
{
	int bottom = stack.count;
	StateId num_copied = 0;
	int first_tag = 1;
	AstNode** result = copy;

	stack_push_ptr(stack, ast)!;
	stack_push_int(stack, CopyastSymbol.COPY_RECURSE.ordinal)!;

	while (stack.count > bottom)
	{
		CopyastSymbol symbol = (CopyastSymbol)stack_pop_int(stack);
		switch (symbol)
		{
			case COPY_SET_RESULT_PTR:
				result = stack_pop_ptr(stack);

			case COPY_RECURSE:
				AstNode* node = stack_pop_ptr(stack);
				switch (node.type)
				{
					case LITERAL:
					{
						Literal* lit = node.obj;
						StateId pos = lit.position;
						int min = lit.code_min;
						int max = lit.code_max;
						if (!is_special(lit) || is_backref(lit))
						{
							pos = (StateId)(pos.overflow_add(*pos_add) ?? PATTERN_TOO_COMPLEX~!);
							num_copied++;
						}
						else if (is_tag(lit) && (flags & COPY_REMOVE_TAGS) != 0)
						{
							min = EMPTY;
							max = -1;
							pos = -1;
						}
						else if (is_tag(lit) && (flags & COPY_MAXIMIZE_FIRST_TAG) != 0 && first_tag != 0)
						{
							if (tag_directions) tag_directions[max] = TRE_TAG_MAXIMIZE;
							first_tag = 0;
						}
						*result = ast_new_literal(allocator, min, max, pos)!;
						Literal* p = (*result).obj;
						p.class = lit.class;
						p.neg_classes = lit.neg_classes;
						if (pos > *max_pos) *max_pos = pos;
					}

					case UNION:
					{
						Union* uni = node.obj;
						*result = ast_new_union(allocator, uni.left, uni.right)!;
						if (*result == null)
						{
							return mem::OUT_OF_MEMORY~;
						}
						Union* tmp = (*result).obj;
						result = &tmp.left;
						stack_push_ptr(stack, uni.right)!;
						stack_push_int(stack, (int)CopyastSymbol.COPY_RECURSE)!;
						stack_push_ptr(stack, &tmp.right)!;
						stack_push_int(stack, (int)CopyastSymbol.COPY_SET_RESULT_PTR)!;
						stack_push_ptr(stack, uni.left)!;
						stack_push_int(stack, (int)CopyastSymbol.COPY_RECURSE)!;
					}

					case CATENATION:
					{
						Catenation* cat = node.obj;
						*result = ast_new_catenation(allocator, cat.left, cat.right)!;
						if (*result == null)
						{
							return mem::OUT_OF_MEMORY~;
						}
						Catenation* tmp = (*result).obj;
						tmp.left = null;
						tmp.right = null;
						result = &tmp.left;

						stack_push_ptr(stack, cat.right)!;
						stack_push_int(stack, (int)CopyastSymbol.COPY_RECURSE)!;
						stack_push_ptr(stack, &tmp.right)!;
						stack_push_int(stack, (int)CopyastSymbol.COPY_SET_RESULT_PTR)!;
						stack_push_ptr(stack, cat.left)!;
						stack_push_int(stack, (int)CopyastSymbol.COPY_RECURSE)!;
					}

					case ITERATION:
					{
						Iteration* iter = node.obj;
						stack_push_ptr(stack, iter.arg)!;
						stack_push_int(stack, (int)CopyastSymbol.COPY_RECURSE)!;
						*result = ast_new_iter(allocator, iter.arg, iter.min, iter.max, iter.minimal)!;
						iter = (*result).obj;
						result = &iter.arg;
					}
				}
		}
	}
	*pos_add = (StateId)((*pos_add).overflow_add(num_copied) ?? PATTERN_TOO_COMPLEX~!);
}

fn void? tre_expand_ast(Allocator allocator, Stack* stack, AstNode* ast, StateId* position, int* tag_directions) @local
{
	int bottom = stack.count;
	StateId pos_add = 0;
	StateId pos_add_total = 0;
	StateId max_pos = 0;
	int iter_depth = 0;

	stack_push_ptr(stack, ast)!;
	stack_push_int(stack, (int)ExpandAstSymbol.EXPAND_RECURSE)!;

	while (stack.count > bottom)
	{
		ExpandAstSymbol symbol = (ExpandAstSymbol)stack_pop_int(stack);
		AstNode* node = stack_pop_ptr(stack);

		switch (symbol)
		{
			case EXPAND_RECURSE:
				switch (node.type)
				{
					case LITERAL:
					{
						Literal* lit = node.obj;
						if (!is_special(lit) || is_backref(lit))
						{
							lit.position = (StateId)(lit.position.overflow_add(pos_add) ?? PATTERN_TOO_COMPLEX~!);
							if (lit.position > max_pos) max_pos = lit.position;
						}
					}
					case UNION:
					{
						Union* uni = node.obj;
						stack_push_ptr(stack, uni.right)!;
						stack_push_int(stack, (int)ExpandAstSymbol.EXPAND_RECURSE)!;
						stack_push_ptr(stack, uni.left)!;
						stack_push_int(stack, (int)ExpandAstSymbol.EXPAND_RECURSE)!;
					}
					case CATENATION:
					{
						Catenation* cat = node.obj;
						stack_push_ptr(stack, cat.right)!;
						stack_push_int(stack, (int)ExpandAstSymbol.EXPAND_RECURSE)!;
						stack_push_ptr(stack, cat.left)!;
						stack_push_int(stack, (int)ExpandAstSymbol.EXPAND_RECURSE)!;
					}
					case ITERATION:
					{
						Iteration* iter = node.obj;
						stack_push_int(stack, pos_add)!;
						stack_push_ptr(stack, node)!;
						stack_push_int(stack, (int)ExpandAstSymbol.EXPAND_AFTER_ITER)!;
						stack_push_ptr(stack, iter.arg)!;
						stack_push_int(stack, (int)ExpandAstSymbol.EXPAND_RECURSE)!;
						if (iter.min > 1 || iter.max > 1) pos_add = 0;
						iter_depth++;
					}
				}

			case EXPAND_AFTER_ITER:
			{
				Iteration* iter = node.obj;
				pos_add = (StateId)stack_pop_int(stack);
				StateId pos_add_last = pos_add;

				if (iter.min > 1 || iter.max > 1)
				{
					AstNode* seq1 = null;
					AstNode* seq2 = null;
					StateId pos_add_save = pos_add;

					long total_copies = (long)iter.min + (long)(iter.max == -1 ? 1 : (iter.max > iter.min ? iter.max - iter.min : 0));
					bool checked_capacity = false;

					// Mandatory sequence copies for repetitions with min > 1.
					for (int j = 0; j < iter.min; j++)
					{
						AstNode* copy = null;
						int flags = (j + 1 < iter.min) ? COPY_REMOVE_TAGS : COPY_MAXIMIZE_FIRST_TAG;
						pos_add_save = pos_add;
						tre_copy_ast(allocator, stack, iter.arg, flags, &pos_add, tag_directions, &copy, &max_pos)!;
						seq1 = seq1 ? ast_new_catenation(allocator, seq1, copy)! : copy;

						if (!checked_capacity)
						{
							checked_capacity = true;
							long step = (long)(pos_add - pos_add_save);
							if (step > 0 && (step * (total_copies - 1) + (long)pos_add) > (long)int::max) return PATTERN_TOO_COMPLEX~;
						}
					}

					// Optional/trailing sequence copies for repetitions with max > min.
					if (iter.max == -1)
					{
						pos_add_save = pos_add;
						tre_copy_ast(allocator, stack, iter.arg, 0, &pos_add, null, &seq2, &max_pos)!;
						seq2 = ast_new_iter(allocator, seq2, 0, -1, false)!;
					}
					else
					{
						for (int j = iter.min; j < iter.max; j++)
						{
							AstNode* copy = null;
							pos_add_save = pos_add;
							tre_copy_ast(allocator, stack, iter.arg, 0, &pos_add, null, &copy, &max_pos)!;
							seq2 = seq2 ? ast_new_catenation(allocator, copy, seq2)! : copy;
							AstNode* tmp = ast_new_literal(allocator, EMPTY, -1, -1)!;
							seq2 = ast_new_union(allocator, tmp, seq2)!;

							if (!checked_capacity)
							{
								checked_capacity = true;
								long step = (long)(pos_add - pos_add_save);
								if (step > 0 && (step * (total_copies - 1) + (long)pos_add) > (long)int::max) return PATTERN_TOO_COMPLEX~;
							}
						}
					}

					pos_add = pos_add_save;
					if (seq1 == null)
					{
						seq1 = seq2;
					}
					else if (seq2 != null)
					{
						seq1 = ast_new_catenation(allocator, seq1, seq2)!;
					}
					if (seq1 == null) return mem::OUT_OF_MEMORY~;

					node.obj = seq1.obj;
					node.type = seq1.type;
				}

				iter_depth--;
				pos_add_total = (StateId)(pos_add_total.overflow_add(pos_add - pos_add_last) ?? PATTERN_TOO_COMPLEX~!);
				if (iter_depth == 0) pos_add = pos_add_total;
			}
		}
	}
	*position = (StateId)((*position).overflow_add(pos_add_total) ?? PATTERN_TOO_COMPLEX~!);
	if (max_pos > *position) *position = max_pos;
}

<*
 @require !regex.contains_char('\0') : "Regex pattern must not contain embedded null bytes"
*>
fn void? re_compile(Regex* preg, String regex, CompileFlags cflags, Allocator allocator = mem) @private
{
	@pool()
	{
		const int INPUT_LIMIT = 1024000;
		if (regex.len >= INPUT_LIMIT) return PATTERN_TOO_COMPLEX~;

		ZString regex_nt = regex.zstr_copy(tmem);

		Stack* stack = stack_new(tmem, 512, 8 * INPUT_LIMIT, 128);
		if (!stack) return mem::OUT_OF_MEMORY~;
		defer catch stack_destroy(stack);

		ParseCtx ctx = {
			.mem      = tmem,
			.stack    = stack,
			.start    = regex_nt,
			.cflags   = cflags,
			.max_backref = -1,
		};

		tre_parse(&ctx)!;

		tre_add_tags(tmem, stack, ctx.node, null)!;

		Tnfa* tnfa = alloc::new_try(allocator, Tnfa)!;
		tnfa.allocator = allocator;
		tnfa.num_submatches = ctx.submatch_id;

		bool success = false;
		defer {
			if (!success) {
				Regex temp_preg = { .__tnfa = tnfa };
				re_free(&temp_preg);
			}
		}

		tnfa.submatch_data = alloc::new_array_try(allocator, SubmatchData, tnfa.num_submatches)!;
		tnfa.num_tags = ctx.node.num_tags;
		tnfa.minimal_tags = alloc::new_array_try(allocator, int, (sz)(tnfa.num_tags * 2 + 1))!;

		if (tnfa.num_tags > 0)
		{
			tnfa.tag_directions = alloc::new_array_try(allocator, int, tnfa.num_tags)!;
			tnfa.tag_directions[0 : tnfa.num_tags] = TRE_TAG_MAXIMIZE;
		}
		tnfa.end_tag = tnfa.num_tags;

		tre_add_tags(tmem, stack, ctx.node, tnfa)!;
		tre_expand_ast(tmem, stack, ctx.node, &ctx.position, tnfa.tag_directions)!;

		Literal* empty_lit = alloc::new_try(tmem, Literal, { .code_min = 0, .code_max = 0, .position = ctx.position })!;
		AstNode* final_node = ast_new_node(tmem, LITERAL, empty_lit)!;
		ctx.position = (StateId)(ctx.position.overflow_add(1) ?? PATTERN_TOO_COMPLEX~!);
		ctx.node = ast_new_catenation(tmem, ctx.node, final_node)!;

		tre_compute_nfl(tmem, stack, ctx.node)!;

		int num_states = ctx.position;
		int[] counts = mem::temp_array(int, num_states);
		int[] offs   = mem::temp_array(int, num_states);

		tre_ast_to_tnfa(tmem, ctx.node, null, counts, offs)!;

		int total_trans = 0;
		for (int i = 0; i < num_states; i++)
		{
			offs[i] = total_trans;
			total_trans = total_trans.overflow_add(counts[i] + 1) ?? PATTERN_TOO_COMPLEX~!;
			counts[i] = 0;
		}

		tnfa.transitions = alloc::new_array_try(allocator, TnfaTransition, total_trans)!;
		tre_ast_to_tnfa(allocator, ctx.node, tnfa.transitions, counts, offs)!;

		tnfa.num_transitions = total_trans;
		tnfa.num_states = num_states;
		tnfa.cflags = cflags;
		tnfa.have_backrefs = ctx.max_backref >= 0;

		if (ctx.node.firstpos)
		{
			int i = 0;
			for (PosAndTags* p = ctx.node.firstpos; p.position >= 0; p++) i++;

			tnfa.initial = alloc::new_array_try(allocator, TnfaTransition, (sz)(i + 1))!;
			i = 0;
			for (PosAndTags* p = ctx.node.firstpos; p.position >= 0; p++)
			{
				tnfa.initial[i].state = &tnfa.transitions[offs[p.position]];
				tnfa.initial[i].state_id = p.position;
				tnfa.initial[i].assertions = p.assertions;
				if (p.tags)
				{
					int j = 0;
					for (j = 0; p.tags[j] >= 0; j++);
					tnfa.initial[i].tags = alloc::new_array_try(allocator, TagId, (sz)(j + 1))!;
					mem::copy(tnfa.initial[i].tags, p.tags, (sz)(j + 1) * int::size);
				}
				i++;
			}
			tnfa.initial[i].state = null;
		}

		if (ctx.node.lastpos && ctx.node.lastpos[0].position >= 0)
		{
			tnfa.final = &tnfa.transitions[offs[ctx.node.lastpos[0].position]];
		}

		// Literal Prefix Optimization (only ASCII byte literals in range 1..127)
		tnfa.first_char = -1;
		if (!(cflags & IGNORE_CASE) && tnfa.initial != null)
		{
			int candidate = -1;
			bool valid = true;
			for (TnfaTransition* ini = tnfa.initial; ini.state != null; ini++)
			{
				if (ini.assertions != 0) { valid = false; break; }
				TnfaTransition* tr = ini.state;
				if (tr == null || tr.state == null) { valid = false; break; }
				for (TnfaTransition* t = tr; t.state != null; t++)
				{
					if (t.code_min != t.code_max || t.code_min <= 0 || t.code_min >= 128 || t.assertions != 0)
					{
						valid = false;
						break;
					}
					if (candidate == -1)
					{
						candidate = t.code_min;
					}
					else if (candidate != t.code_min)
					{
						valid = false;
						break;
					}
				}
				if (!valid) break;
			}
			if (valid && candidate >= 0)
			{
				tnfa.first_char = candidate;
			}
		}

		preg.re_nsub = ctx.submatch_id - 1;
		preg.__tnfa = tnfa;

		success = true;
		stack_destroy(stack);
	};
}

fn bool check_assertions(int assertions, CompileFlags cflags, int prev_c, int next_c, RegOff pos, sz str_len, ExecFlags eflags) @local @inline
{
	bool notbol = (bool)(eflags & NOT_BOL);
	bool noteol = (bool)(eflags & NOT_EOL);
	switch
	{
		case (assertions & ASSERT_AT_BOL)    != 0 && (pos > 0 || notbol) && (prev_c != '\n' || !(cflags & NEWLINE)):
		case (assertions & ASSERT_AT_EOL)    != 0 && (pos < str_len || noteol) && (next_c != '\n' || !(cflags & NEWLINE)):
		case (assertions & ASSERT_AT_BOW)    != 0 && (is_word_char(prev_c) || !is_word_char(next_c)):
		case (assertions & ASSERT_AT_EOW)    != 0 && (!is_word_char(prev_c) || is_word_char(next_c)):
		case (assertions & ASSERT_AT_WB)     != 0 && (is_word_char(prev_c) == is_word_char(next_c)):
		case (assertions & ASSERT_AT_WB_NEG) != 0 && (is_word_char(prev_c) != is_word_char(next_c)):
			return true;
	}
	return false;
}

fn bool check_char_classes(TnfaTransition* trans, Tnfa* tnfa, int prev_c) @local @inline
{
	bool icase = (bool)(tnfa.cflags & IGNORE_CASE);
	if ((trans.assertions & ASSERT_CHAR_CLASS) != 0)
	{
		int class = trans.u_class_or_backref;
		if (!icase)
		{
			if (!tre_isctype(prev_c, class)) return true;
		}
		else
		{
			if (!tre_isctype(ascii::@to_lower((char)prev_c), class) &&
				!tre_isctype(ascii::@to_upper((char)prev_c), class)) return true;
		}
	}
	if ((trans.assertions & ASSERT_CHAR_CLASS_NEG) != 0)
	{
		if (trans.neg_classes != null)
		{
			if (tre_neg_char_classes_match(trans.neg_classes, prev_c, icase)) return true;
		}
	}
	return false;
}

fn int decode_utf8(char* s, int* len) @private
{
	if (*s == 0)
	{
		*len = 0;
		return 0;
	}
	sz width = 4;
	Char32? cp_opt = conv::utf8_to_char32(s, &width);

	if (catch cp_opt)
	{
		*len = 1;
		return (int)(*s & 0xFF);
	}

	*len = (int)width;
	return (int)cp_opt;
}

fn int decode_utf8_slice(String str, sz offset, int* len) @local @inline
{
	if (offset >= str.len)
	{
		*len = 0;
		return 0;
	}
	sz remain = str.len - offset;
	sz width = (remain < 4) ? remain : 4;

	Char32? cp_opt = conv::utf8_to_char32(&str[offset], &width);

	if (catch cp_opt)
	{
		*len = 1;
		return (int)str[offset];
	}

	*len = (int)width;
	return (int)cp_opt;
}

fn void tre_fill_pmatch(sz nmatch, RegMatch* pmatch, Tnfa* tnfa, TagId* tags, RegOff match_eo) @local
{
	sz limit = 0;
	if (match_eo >= 0)
	{
		limit = (tnfa.num_submatches < nmatch) ? tnfa.num_submatches : nmatch;
		SubmatchData* submatch_data = tnfa.submatch_data;

		foreach (idx, data : submatch_data[0 : limit])
		{
			if (data.so_tag == tnfa.end_tag)
			{
				pmatch[idx].rm_so = match_eo;
			}
			else
			{
				pmatch[idx].rm_so = (data.so_tag >= 0 && tags) ? tags[data.so_tag] : -1;
			}

			if (data.eo_tag == tnfa.end_tag)
			{
				pmatch[idx].rm_eo = match_eo;
			}
			else
			{
				pmatch[idx].rm_eo = (data.eo_tag >= 0 && tags) ? tags[data.eo_tag] : -1;
			}

			if (pmatch[idx].rm_so == -1 || pmatch[idx].rm_eo == -1)
			{
				pmatch[idx].rm_so = -1;
				pmatch[idx].rm_eo = -1;
			}
		}

		foreach (idx, data : submatch_data[0 : limit])
		{
			int* parents = data.parents;
			if (parents != null)
			{
				for (int j = 0; parents[j] >= 0; j++)
				{
					if (pmatch[idx].rm_so < pmatch[parents[j]].rm_so ||
						pmatch[idx].rm_eo > pmatch[parents[j]].rm_eo)
					{
						pmatch[idx].rm_so = -1;
						pmatch[idx].rm_eo = -1;
					}
				}
			}
		}
	}

	if (limit < nmatch)
	{
		foreach (&match : pmatch[limit : nmatch - limit])
		{
			*match = { .rm_so = -1, .rm_eo = -1 };
		}
	}
}

fn void? bt_stack_push(TreBacktrack** pstack, Tnfa* tnfa, RegOff pos, RegOff pos_add_next, int prev_c, TnfaTransition* trans, int next_c, TagId* tags, int* states_seen) @local @inline
{
	TreBacktrack* stack = *pstack;
	if (!stack.next)
	{
		TreBacktrack* s_node = alloc::new_try(tmem, TreBacktrack)!;
		s_node.prev = stack;
		s_node.next = null;
		TagId[] tag_buf = alloc::new_array_try(tmem, TagId, tnfa.num_tags)!;
		s_node.item.tags = tag_buf;
		s_node.item.states_seen = alloc::alloc_array_try(tmem, int, tnfa.num_states)!;
		stack.next = s_node;
		*pstack = s_node;
	}
	else
	{
		*pstack = stack.next;
	}

	TreBacktrack* active = *pstack;
	active.item.pos = pos;
	active.item.pos_add_next = pos_add_next;
	active.item.prev_c = prev_c;
	active.item.state = trans.state;
	active.item.state_id = trans.state_id;
	active.item.next_c = next_c;
	for (int i = 0; i < tnfa.num_states; i++)
	{
		active.item.states_seen[i] = states_seen[i];
	}

	for (int i = 0; i < tnfa.num_tags; i++)
	{
		active.item.tags[i] = tags[i];
	}

	TagId* tmp = trans.tags;
	if (tmp)
	{
		while (*tmp >= 0)
		{
			active.item.tags[*tmp] = (TagId)pos;
			tmp++;
		}
	}
}

fn void get_next_wchar_slice(String str, int* prev_c, int* next_c, RegOff* pos, RegOff* pos_add_next) @local @inline
{
	*prev_c = *next_c;
	*pos += *pos_add_next;
	int len = 0;
	*next_c = decode_utf8_slice(str, (sz)*pos, &len);
	if (len <= 0)
	{
		*pos_add_next = 1;
	}
	else
	{
		*pos_add_next = len;
	}
}

fn void? tre_tnfa_run_backtrack(Tnfa* tnfa, String string, TagId* match_tags, ExecFlags eflags, RegOff* match_end_ofs, int initial_prev_c = 0) @local
{
	int prev_c = 0;
	// Shifted into prev_c on the first get_next_wchar_slice call.
	int next_c = initial_prev_c;
	RegOff pos = 0;
	RegOff pos_add_next = 1;
	RegOff pos_add_next_start = 1;

	int next_c_start = 0;
	RegOff pos_start = -1;

	RegOff match_eo = -1;
	TagId* tags = null;
	TnfaTransition* state = null;
	int* states_seen = null;

	TreBacktrack* stack = alloc::new_try(tmem, TreBacktrack)!;
	stack.prev = null;
	stack.next = null;

	if (tnfa.num_tags > 0)
	{
		tags = alloc::new_array_try(tmem, TagId, tnfa.num_tags)!;
	}

	RegMatch* pmatch = null;
	if (tnfa.num_submatches > 0)
	{
		pmatch = alloc::new_array_try(tmem, RegMatch, tnfa.num_submatches)!;
	}

	if (tnfa.num_states > 0)
	{
		states_seen = alloc::new_array_try(tmem, int, tnfa.num_states)!;
	}

	const int M_PROCESS = 0;
	const int M_BACKTRACK = 1;
	const int M_RETRY = 2;
	const int M_EXIT = 3;

	int mstate = M_RETRY;

	while (mstate != M_EXIT)
	{
		switch (mstate)
		{
			case M_RETRY:
			{
				for (int i = 0; i < tnfa.num_tags; i++)
				{
					tags[i] = -1;
					if (match_tags) match_tags[i] = -1;
				}
				for (int i = 0; i < tnfa.num_states; i++)
				{
					states_seen[i] = -1;
				}
				state = null;
				pos = pos_start;
				pos_add_next = pos_add_next_start;

				get_next_wchar_slice(string, &prev_c, &next_c, &pos, &pos_add_next);

				pos_start = pos;
				next_c_start = next_c;
				pos_add_next_start = pos_add_next;

				TagId* next_tags = null;
				for (TnfaTransition* trans_i = tnfa.initial; trans_i.state; trans_i++)
				{
					if (trans_i.assertions != 0 &&
						check_assertions(trans_i.assertions, tnfa.cflags, prev_c, next_c, pos, string.len, eflags))
					{
						continue;
					}
					if (state == null)
					{
						state = trans_i.state;
						next_tags = trans_i.tags;
					}
					else
					{
						bt_stack_push(&stack, tnfa, pos, pos_add_next, prev_c, trans_i, next_c, tags, states_seen)!;
					}
				}

				if (next_tags)
				{
					for (; *next_tags >= 0; next_tags++)
					{
						tags[*next_tags] = (TagId)pos;
					}
				}

				if (state == null) { mstate = M_BACKTRACK; }
				else { mstate = M_PROCESS; }
			}

			case M_PROCESS:
			{
				if (state == tnfa.final)
				{
					if (match_eo < pos || (match_eo == pos && match_tags && tre_tag_order(tnfa.num_tags, tnfa.tag_directions, tags, match_tags) != 0))
					{
						match_eo = pos;
						if (match_tags)
						{
							for (int i = 0; i < tnfa.num_tags; i++)
							{
								match_tags[i] = tags[i];
							}
						}
					}
					mstate = M_BACKTRACK;
					break;
				}

				int empty_br_match = 0;
				TnfaTransition* trans_i = state;
				if (trans_i.state && (trans_i.assertions & ASSERT_BACKREF) != 0)
				{
					RegOff so, eo;
					int bt = trans_i.u_class_or_backref;
					RegOff bt_len;
					int result = -1;

					tre_fill_pmatch((sz)(bt + 1), pmatch, tnfa, tags, pos);
					so = pmatch[bt].rm_so;
					eo = pmatch[bt].rm_eo;
					bt_len = eo - so;

					if (so >= 0 && eo >= so && (sz)(pos + bt_len) <= string.len)
					{
						RegOff post = pos + bt_len;
						bool can_follow = false;
						int c_after = 0;
						if (post < string.len)
						{
							int dummy_len = 0;
							c_after = decode_utf8_slice(string, post, &dummy_len);
						}

						for (TnfaTransition* succ = state; succ.state; succ++)
						{
							if (succ.state == tnfa.final)
							{
								can_follow = true;
								break;
							}
							for (TnfaTransition* tr = succ.state; tr.state; tr++)
							{
								if (tr.code_min < 0 || tr.assertions != 0 ||
									(post < string.len && c_after >= tr.code_min && c_after <= tr.code_max))
								{
									can_follow = true;
									break;
								}
							}
							if (can_follow) break;
						}

						if (can_follow)
						{
							result = (bt_len == 0) ? 0 : (mem::equals(&string[so], &string[pos], bt_len) ? 0 : 1);
						}
					}

					if (result == 0)
					{
						if (bt_len == 0 && states_seen[trans_i.state_id] == pos)
						{
							mstate = M_BACKTRACK;
							break;
						}
						if (bt_len == 0) states_seen[trans_i.state_id] = pos;

						pos += bt_len;
						pos_add_next = 0;

						get_next_wchar_slice(string, &prev_c, &next_c, &pos, &pos_add_next);
					}
					else
					{
						mstate = M_BACKTRACK;
						break;
					}
				}
				else
				{
					if (next_c == 0 && pos >= string.len)
					{
						mstate = M_BACKTRACK;
						break;
					}
					get_next_wchar_slice(string, &prev_c, &next_c, &pos, &pos_add_next);
				}

				TnfaTransition* next_state = null;
				int* next_tags = null;
				for (trans_i = state; trans_i.state; trans_i++)
				{
					if (prev_c >= trans_i.code_min && prev_c <= trans_i.code_max)
					{
						if (trans_i.assertions != 0
							&& (check_assertions(trans_i.assertions, tnfa.cflags, prev_c, next_c, pos, string.len, eflags)
							|| check_char_classes(trans_i, tnfa, prev_c)))
						{
							continue;
						}

						if (next_state == null)
						{
							next_state = trans_i.state;
							next_tags = trans_i.tags;
						}
						else
						{
							bt_stack_push(&stack, tnfa, pos, pos_add_next, prev_c, trans_i, next_c, tags, states_seen)!;
						}
					}
				}

				if (next_state != null)
				{
					state = next_state;
					if (next_tags)
					{
						while (*next_tags >= 0)
						{
							tags[*next_tags] = (TagId)pos;
							next_tags++;
						}
					}
				}
				else
				{
					mstate = M_BACKTRACK;
				}
			}

			case M_BACKTRACK:
			{
				if (stack.prev)
				{
					pos = stack.item.pos;
					pos_add_next = stack.item.pos_add_next;
					prev_c = stack.item.prev_c;
					state = stack.item.state;
					next_c = stack.item.next_c;
					for (int i = 0; i < tnfa.num_tags; i++)
					{
						tags[i] = stack.item.tags[i];
					}
					for (int i = 0; i < tnfa.num_states; i++)
					{
						states_seen[i] = stack.item.states_seen[i];
					}
					stack = stack.prev;
					mstate = M_PROCESS;
				}
				else if (match_eo < 0)
				{
					if (pos_start >= string.len) { mstate = M_EXIT; }
					else
					{
						next_c = next_c_start;
						mstate = M_RETRY;
					}
				}
				else
				{
					mstate = M_EXIT;
				}
			}

			case M_EXIT:
				break;
		}
	}

	*match_end_ofs = match_eo;
	if (match_eo < 0) return NO_MATCH~;
}

fn void? tre_tnfa_run_parallel(Tnfa* tnfa, String string, TagId* match_tags, ExecFlags eflags, RegOff* match_end_ofs, RegexScratchpad* scratch, int initial_prev_c = 0) @local
{
	int prev_c = initial_prev_c;
	int next_c = 0;
	int next_len = 0;

	next_c = decode_utf8_slice(string, 0, &next_len);

	RegOff pos = 0;
	sz str_len = string.len;
	int num_tags = (match_tags != null) ? tnfa.num_tags : 0;
	int num_states = tnfa.num_states;

	TagId* tmp_tags = null;
	TreTnfaReach* reach_next = null;
	TreTnfaReach* reach = null;
	TreReachPos* reach_pos = null;

	if (scratch && scratch.capacity_states >= (sz)num_states && (num_tags == 0 || scratch.capacity_tags >= (sz)num_tags))
	{
		reach_next = scratch.reach_next.ptr;
		reach = scratch.reach.ptr;
		reach_pos = scratch.reach_pos.ptr;
		tmp_tags = scratch.tmp_tags.ptr;

		if (num_tags > 0)
		{
			TagId* tags_block = scratch.tags_block.ptr;
			for (int i = 0; i < num_states; i++)
			{
				reach[i].tags = &tags_block[i * num_tags];
				reach_next[i].tags = &tags_block[(num_states + i) * num_tags];
				reach_pos[i].pos = -1;
			}
		}
		else
		{
			for (int i = 0; i < num_states; i++)
			{
				reach_pos[i].pos = -1;
			}
		}
	}
	else
	{
		if (num_tags > 0)
		{
			tmp_tags = alloc::new_array_try(tmem, TagId, num_tags)!;
		}

		reach_next = alloc::new_array_try(tmem, TreTnfaReach, (sz)(num_states + 1))!;
		reach = alloc::new_array_try(tmem, TreTnfaReach, (sz)(num_states + 1))!;
		reach_pos = alloc::alloc_array_try(tmem, TreReachPos, num_states)!;

		if (num_tags > 0)
		{
			TagId* tags_block = alloc::new_array_try(tmem, TagId, (sz)(num_states * 2 * num_tags))!;
			for (int i = 0; i < num_states; i++)
			{
				reach[i].tags = &tags_block[i * num_tags];
				reach_next[i].tags = &tags_block[(num_states + i) * num_tags];
				reach_pos[i].pos = -1;
			}
		}
		else
		{
			for (int i = 0; i < num_states; i++)
			{
				reach_pos[i].pos = -1;
			}
		}
	}

	RegOff match_eo = -1;
	TreTnfaReach* reach_next_i = reach_next;

	while (true)
	{
		// Literal prefix fast-path acceleration
		if (match_eo == -1 && reach_next_i == reach_next && tnfa.first_char >= 0 && next_c != tnfa.first_char)
		{
			if ((sz)pos < str_len)
			{
				if (try skip = string[pos ..].index_of_char((char)tnfa.first_char))
				{
					if (skip > 0)
					{
						pos += (RegOff)skip;
						prev_c = (int)string[pos - 1];
						next_c = decode_utf8_slice(string, (sz)pos, &next_len);
					}
				}
				else
				{
					break;
				}
			}
			else
			{
				break;
			}
		}

		// Add initial states
		if (match_eo == -1)
		{
			TnfaTransition* trans_i = tnfa.initial;
			while (trans_i && trans_i.state)
			{
				if (reach_pos[trans_i.state_id].pos < pos)
				{
					if (trans_i.assertions != 0
						&& check_assertions(trans_i.assertions, tnfa.cflags, prev_c, next_c, pos, str_len, eflags))
					{
						trans_i++;
						continue;
					}

					reach_next_i.state = trans_i.state;
					if (num_tags > 0) reach_next_i.tags[0 : num_tags] = -1;

					int* tag_i = trans_i.tags;
					if (tag_i)
					{
						for (int j = 0; tag_i[j] >= 0; j++)
						{
							if (tag_i[j] < num_tags) reach_next_i.tags[tag_i[j]] = (TagId)pos;
						}
					}

					if (reach_next_i.state == tnfa.final && (match_eo == -1 || (num_tags > 0 && reach_next_i.tags[0] <= match_tags[0])))
					{
						match_eo = pos;
						if (num_tags > 0) mem::copy(match_tags, reach_next_i.tags, num_tags * int::size);
					}

					reach_pos[trans_i.state_id].pos = pos;
					reach_pos[trans_i.state_id].tags = &reach_next_i.tags;
					reach_next_i++;
				}
				trans_i++;
			}
			reach_next_i.state = null;
		}
		else
		{
			if (num_tags == 0 || reach_next_i == reach_next) break;
		}

		if (next_c == 0 && pos >= str_len) break;

		// Move window forward
		prev_c = next_c;
		pos += next_len;
		next_c = decode_utf8_slice(string, (sz)pos, &next_len);

		// Swap reach
		TreTnfaReach* tmp_reach = reach;
		reach = reach_next;
		reach_next = tmp_reach;
		reach_next_i = reach_next;

		// Reset reach_next for the next iteration
		for (int i = 0; i < num_states; i++) reach_next[i].state = null;

		// Transitions
		TreTnfaReach* reach_i = reach;
		reach_next_i = reach_next;

		while (reach_i.state)
		{
			TnfaTransition* trans_i = reach_i.state;
			while (trans_i.state)
			{
				if (prev_c >= trans_i.code_min && prev_c <= trans_i.code_max)
				{
					if (trans_i.assertions != 0
						&& (check_assertions(trans_i.assertions, tnfa.cflags, prev_c, next_c, pos, str_len, eflags)
						|| check_char_classes(trans_i, tnfa, prev_c)))
					{
						trans_i++;
						continue;
					}

					if (num_tags > 0) mem::copy(tmp_tags, reach_i.tags, num_tags * int::size);
					TagId* tags = trans_i.tags;
					if (tags)
					{
						for (int j = 0; tags[j] >= 0; j++)
						{
							if (tags[j] < num_tags) tmp_tags[tags[j]] = (TagId)pos;
						}
					}

					if (reach_pos[trans_i.state_id].pos < pos)
					{
						reach_next_i.state = trans_i.state;
						TagId* swap_tags = reach_next_i.tags;
						reach_next_i.tags = tmp_tags;
						tmp_tags = swap_tags;

						reach_pos[trans_i.state_id].pos = pos;
						reach_pos[trans_i.state_id].tags = &reach_next_i.tags;

						if (reach_next_i.state == tnfa.final && (match_eo == -1 || (num_tags > 0 && reach_next_i.tags[0] <= match_tags[0])))
						{
							match_eo = pos;
							if (num_tags > 0) mem::copy(match_tags, reach_next_i.tags, num_tags * int::size);
						}
						reach_next_i++;
					}
					else if (num_tags > 0)
					{
						if (tre_tag_order(num_tags, tnfa.tag_directions, tmp_tags, *reach_pos[trans_i.state_id].tags))
						{
							TagId* tmp_iptr = *reach_pos[trans_i.state_id].tags;
							*reach_pos[trans_i.state_id].tags = tmp_tags;
							if (trans_i.state == tnfa.final)
							{
								match_eo = pos;
								mem::copy(match_tags, *reach_pos[trans_i.state_id].tags, num_tags * int::size);
							}
							tmp_tags = tmp_iptr;
						}
					}
				}
				trans_i++;
			}
			reach_i++;
		}
	}

	*match_end_ofs = match_eo;
	if (match_eo < 0) return NO_MATCH~;
}

fn void? re_exec(Regex* preg, String string, sz nmatch, RegMatch* pmatch, ExecFlags eflags, RegexScratchpad* scratch, int initial_prev_c = 0) @private
{
	@pool()
	{
		Tnfa* tnfa = preg.__tnfa;
		if (!tnfa) return UNINITIALIZED_REGEX~;

		TagId* match_tags = null;
		if (tnfa.num_tags > 0)
		{
			if (scratch && scratch.match_tags.len >= (sz)tnfa.num_tags)
			{
				match_tags = scratch.match_tags.ptr;
			}
			else
			{
				match_tags = mem::talloc_array(TagId, tnfa.num_tags);
			}
			match_tags[0 : tnfa.num_tags] = -1;
		}

		RegOff match_end_ofs = -1;

		if (tnfa.have_backrefs)
		{
			tre_tnfa_run_backtrack(tnfa, string, match_tags, eflags, &match_end_ofs, initial_prev_c)!;
		}
		else
		{
			tre_tnfa_run_parallel(tnfa, string, match_tags, eflags, &match_end_ofs, scratch, initial_prev_c)!;
		}

		if (pmatch && nmatch > 0)
		{
			tre_fill_pmatch(nmatch, pmatch, tnfa, match_tags, match_end_ofs);
		}
	};
}

fn void re_free(Regex* preg) @private
{
	Tnfa* tnfa = preg.__tnfa;
	if (!tnfa) return;
	Allocator allocator = tnfa.allocator;

	if (tnfa.transitions)
	{
		for (int i = 0; i < tnfa.num_transitions; i++)
		{
			if (tnfa.transitions[i].state)
			{
				if (tnfa.transitions[i].tags)        alloc::free(allocator, tnfa.transitions[i].tags);
				if (tnfa.transitions[i].neg_classes) alloc::free(allocator, tnfa.transitions[i].neg_classes);
			}
		}
		alloc::free(allocator, tnfa.transitions);
	}

	if (tnfa.initial)
	{
		for (sz i = 0; tnfa.initial[i].state; i++)
		{
			if (tnfa.initial[i].tags) alloc::free(allocator, tnfa.initial[i].tags);
		}
		alloc::free(allocator, tnfa.initial);
	}

	if (tnfa.submatch_data)
	{
		for (sz i = 0; i < tnfa.num_submatches; i++)
		{
			if (tnfa.submatch_data[i].parents) alloc::free(allocator, tnfa.submatch_data[i].parents);
		}
		alloc::free(allocator, tnfa.submatch_data);
	}

	if (tnfa.tag_directions) alloc::free(allocator, tnfa.tag_directions);
	if (tnfa.minimal_tags)   alloc::free(allocator, tnfa.minimal_tags);
	if (tnfa.firstpos_chars) alloc::free(allocator, tnfa.firstpos_chars);
	alloc::free(allocator, tnfa);
	preg.__tnfa = null;
}