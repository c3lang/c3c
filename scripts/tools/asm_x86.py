#!/usr/bin/env python3
"""Creates the table of x86 inline asm instructions.

  asm_x86.py csv instructions.xml x86_instructions.csv [--llvm-mc path]
  asm_x86.py generate x86_instructions.csv x86_instructions.h

instructions.xml is from https://uops.info/xml.html, which has the operands from Intel XED (Apache 2.0).
The current CSV is from the version of 2026-03-29, using LLVM 23.
The CSV has one row for each form of an instruction, with the operands in the order that C3 uses, destination first.
llvm-mc translates the names to AT&T, and drops the forms that LLVM doesn't support.
"""
import argparse, collections, csv, re, subprocess, textwrap
import xml.etree.ElementTree as ET

FIELDS = ['name', 'arch', 'operands', 'clobbers', 'isa']
GPR = ['RAX', 'RCX', 'RDX', 'RBX', 'RSP', 'RBP', 'RSI', 'RDI', *(f'R{i}' for i in range(8, 16))]
GPR_FAMILY = {}
for reg in GPR[:4]:
	for name in (reg, 'E' + reg[1:], reg[1:], reg[1] + 'L', reg[1] + 'H'): GPR_FAMILY[name] = reg
for reg in GPR[4:8]:
	for name in (reg, 'E' + reg[1:], reg[1:], reg[1:] + 'L'): GPR_FAMILY[name] = reg
for reg in GPR[8:]:
	for name in (reg, reg + 'D', reg + 'W', reg + 'B'): GPR_FAMILY[name] = reg
# Registers which the compiler doesn't track, so changing them isn't a clobber.
UNTRACKED = re.compile(r'IA32_\w+|RIP|EIP|IP|X87\w+|XCR\d|MSRS|MXCSR|TSC|TSCAUX|SSP|GDTR|LDTR|IDTR|TR|CR\d|DR\d|[CDEFGS]S|[FG]SBASE|KERNEL_GS_BASE|UIF|\w*STACK\w*|XMM\d+_\w+')

# These call, run other code or restore registers, and the data doesn't say which registers they change.
UNKNOWN_CHANGES = re.compile('CALL.*|JMP.*|VMRUN|VMCALL|VMMCALL|VMLAUNCH|VMRESUME|VMFUNC|TDCALL|SEAM.*|ENCL[SUV]|GETSEC|RSM|SYSENTER|SYSCALL|INT|INT[13]|F?XRSTOR.*|'
                             'VZERO.*|F?EMMS|LDTILECFG|TILERELEASE')
# The data lists registers which are read as written for AMD LWP, and misses that the VIA instructions change rdi.
WRONG_DATA = re.compile('LWP.*|LLWPCB|SLWPCB|XSTORE.*|XCRYPT.*|XSHA.*|REP_X.*')
# The data misses that these change the flags.
CHANGES_FLAGS = {'PBNDKB', 'CLRSSBSY', 'RSTORSSP'}
# LLVM accepts the memory forms on 32 bit x86, but encodes them as 32 bit instructions.
ONLY_X64 = re.compile(r'v?p(insr|extr)q|v?cvtu?si2s[dsh]q')
# Written in asm_x86.c, since they need more than the data has.
HAND_WRITTEN = {'movl', 'movq', 'xchgb', 'xchgw', 'xchgl', 'xchgq', 'pushw', 'pushl', 'popl', 'iret', 'iretw', 'iretl', 'iretq', 'uiret', 'invlpga', 'vmload',
                *(name + suffix for name in ('shl', 'shr', 'sar', 'rol', 'ror', 'rcl', 'rcr') for suffix in 'bwlq')}


class Unsupported(Exception):
	pass


def reg_class(regs, width):
	if all(r in GPR_FAMILY for r in regs):
		if len(regs) == 1: return '$' + regs[0].lower()
		# No size means the size of an address.
		return f'r{width or 64}'
	if all(re.fullmatch(r'[XYZ]MM\d+', r) for r in regs):
		if len(regs) == 1: raise Unsupported('fixed vector register')
		return {'X': 'v128', 'Y': 'v256', 'Z': 'v512'}[regs[0][0]]
	if all(re.fullmatch(r'CR\d+', r) for r in regs): return 'ctrl'
	kind = re.sub(r'\d+|\(\d+\)', '', regs[0])
	raise Unsupported({'K': 'mask register', 'MM': 'MMX register', 'ST': 'x87 register', 'TMM': 'tile register', 'DR': 'debug register',
	                   'BND': 'bound register'}.get(kind, 'segment register'))


def access(op, legacy_vector):
	read, write = op.get('r') == '1', op.get('w') == '1'
	if not write: return ''
	# What isn't written keeps its value.
	if op.get('conditionalWrite') == '1' or legacy_vector and int(op.get('width', 128)) < 128: read = True
	return 'rw:' if read else 'w:'


def intel_operand(op, number, arch, use_sizes):
	kind = op.get('type')
	if kind == 'reg':
		regs = op.text.split(',')
		return regs[min(number, len(regs) - 1)]
	if kind in ('mem', 'agen'): return (op.get('memory-prefix', '') if use_sizes else '') + (' [RAX]' if arch == 'x64' else ' [EAX]')
	# Small values are part of the name in AT&T syntax for some instructions, like vcmpltpd.
	return op.text or str((1 << (int(op.get('width')) - 1)) - 1 - number)


def read_forms(path):
	skipped = collections.Counter()
	for _, node in ET.iterparse(path):
		if node.tag == 'architecture': node.clear()
		if node.tag != 'instruction': continue
		try:
			yield convert_form(node)
		except Unsupported as e:
			skipped[str(e)] += 1
		node.clear()
	print('Skipped forms:')
	for reason, count in skipped.most_common(): print(f'  {count:6} {reason}')


def convert_form(node):
	attr = node.attrib
	if attr['extension'].startswith('APX'): raise Unsupported('APX')
	for name in ('mask', 'zeroing', 'bcast', 'sae', 'roundc'):
		if attr.get(name) == '1': raise Unsupported('masking, broadcast or rounding')
	attr['asm'] = re.sub(r'^\{(load|store|vex|evex)\} ', '', attr['asm'])
	if attr.get('locked') == '1' or attr.get('rep') == '1' or ' ' in attr['asm']: raise Unsupported('prefix or explicit encoding')
	if attr['extension'] in ('X87', 'MPX') or attr['category'] == 'X87_ALU': raise Unsupported(attr['extension'])
	if UNKNOWN_CHANGES.fullmatch(attr['iclass']): raise Unsupported('unknown register changes')
	if WRONG_DATA.fullmatch(attr['iclass']): raise Unsupported('wrong data')
	if attr.get('high8') == '1': raise Unsupported('high byte variant')
	# These keep the old value if shadow stacks are off or if the read fails, or only write a part of the memory.
	may_skip_write = attr['iclass'].startswith(('RDSSP', 'VMREAD', 'VMASKMOVP', 'VPMASKMOV', 'FXSAVE', 'XSAVEC', 'XSAVES'))
	legacy = attr.get('vex') != '1' and attr.get('evex') != '1'
	operands, intel, clobbers = [], [], {'cc'} if attr['iclass'] in CHANGES_FLAGS else set()
	is_string = any(op.get('flag_DF') == 'r' for op in node.findall('operand'))
	for op in node.findall('operand'):
		kind = op.get('type')
		if 'memory-suffix' in op.attrib: raise Unsupported('masking, broadcast or rounding')
		if op.get('multireg'): raise Unsupported('register block')
		if op.get('suppressed') == '1':
			if is_string and kind == 'mem': clobbers.add(op.get('base').lower())
			if op.get('w') != '1': continue
			if kind == 'flags': clobbers.add('cc')
			if kind != 'reg': continue
			for reg in op.text.split(','):
				if reg in GPR_FAMILY: clobbers.add(GPR_FAMILY[reg].lower())
				elif re.fullmatch(r'[XYZ]MM\d+', reg): clobbers.add('xmm' + reg[3:])
				elif not UNTRACKED.fullmatch(reg): raise Unsupported(f'changes {reg}')
			continue
		if kind == 'reg':
			regs = op.text.split(',')
			regs = [r for r in regs if not (r in GPR_FAMILY and r[-1] == 'H')]
			cls = reg_class(regs, op.get('width'))
			mode = access(op, legacy and cls == 'v128')
			if mode == 'w:' and may_skip_write and cls[0] != 'v': mode = 'rw:'
			if mode == 'w:' and attr.get('no_src_dest_match') == '1': mode = 'w&:'
			operands.append(mode + cls)
		elif kind == 'mem':
			if op.get('VSIB', '0') != '0': raise Unsupported('vector index')
			if op.get('moffs', '0') != '0': raise Unsupported('64 bit address')
			mode = access(op, False)
			operands.append(('rw:' if mode == 'w:' and may_skip_write else mode) + 'mem')
		elif kind == 'agen':
			if attr['agen'] != 'B': raise Unsupported('address variant')
			operands.append('mem')
		elif kind == 'imm':
			if op.get('implicit') == '1': raise Unsupported('implicit immediate')
			# The largest valid value is 15.
			if attr['iclass'].startswith('VPERMIL2'): op.text = '3'
			# With 64 bit operands a 32 bit immediate is sign extended.
			is_wide = any(o.get('width') == '64' and o.get('type') in ('reg', 'mem') for o in node.findall('operand'))
			operands.append(('immi' if op.get('width') == '32' and is_wide else 'imm') + op.get('width'))
		else:
			raise Unsupported('jump')
		intel.append(op)
	return attr, operands, sorted(clobbers), intel


def is_same_order(line, args):
	"""Almost all instructions have the operands reversed in AT&T syntax, but not all."""
	att = re.findall(r'%[a-z]+\d*[a-z]?(?![^(]*\))|\$-?\d+|\([^)]*\)', line)
	args = ['(' if '[' in a else GPR_FAMILY.get(a, a) if a[0].isalpha() else '$' + a for a in args]
	att = ['(' if a[0] == '(' else GPR_FAMILY.get(a[1:].upper(), a[1:].upper()) if a[0] == '%' else a for a in att]
	att = [a for a in att if a in args]
	if len(args) < 2 or att == args[::-1] or line.split()[0] in HAND_WRITTEN: return False
	if att == args: return True
	raise ValueError(f'Unexpected operands: {line} {args}')


def translate(forms, llvm_mc, arch):
	"""Returns the AT&T name of each form, or None if LLVM doesn't support it."""
	names = run_llvm_mc(forms, llvm_mc, arch, True)
	# Some instructions, like prefetches, only allow memory without a size.
	return [name or other for name, other in zip(names, run_llvm_mc(forms, llvm_mc, arch, False))]


def run_llvm_mc(forms, llvm_mc, arch, use_sizes):
	lines = ['.intel_syntax noprefix']
	all_args = [[intel_operand(op, n, arch, use_sizes) for n, op in enumerate(form[3], 1)] for form in forms]
	for i, (form, args) in enumerate(zip(forms, all_args)):
		lines.append(f'form{i}:\n{form[0]["asm"]} {", ".join(args)}')
	triple = {'x64': 'x86_64-linux-gnu', 'x86': 'i686-linux-gnu'}[arch]
	out = subprocess.run([llvm_mc, '-triple', triple, '-mattr=+64bit-mode' if arch == 'x64' else '-mattr=+32bit-mode', '-output-asm-variant=0'],
	                     input='\n'.join(lines) + '\n', capture_output=True, text=True).stdout
	names, current = [None] * len(forms), None
	for line in out.splitlines():
		line = line.split('#')[0].strip()
		if match := re.fullmatch(r'form(\d+):', line):
			current = int(match[1])
		elif line and current is not None and not line.startswith('.'):
			name = line.split()[0]
			if is_same_order(line, all_args[current]): print(f'Skipped {name}, which has the operands in Intel order')
			elif arch == 'x64' or not ONLY_X64.fullmatch(name): names[current] = name
			current = None
	return names


def create_csv(args):
	forms = list(read_forms(args.xml))
	x64, x86 = translate(forms, args.llvm_mc, 'x64'), translate(forms, args.llvm_mc, 'x86')
	rows, dropped = {}, collections.Counter()
	for (attr, operands, clobbers, _), name64, name32 in zip(forms, x64, x86):
		if attr['extension'] == 'LONGMODE': name32 = None
		if not name64 and not name32: dropped[attr['extension']] += 1
		for name in sorted({name64, name32} - {None}):
			arch = 'both' if name64 == name32 else 'x64' if name == name64 else 'x86'
			row = (name, arch, ', '.join(operands), ' '.join(clobbers))
			rows.setdefault(row, (attr['extension'],))
	if not rows: raise SystemExit(f'{args.llvm_mc} did not accept any instruction')
	print('Dropped by LLVM:', dict(dropped.most_common()))
	with open(args.csv, 'w', newline='') as f:
		out = csv.writer(f, lineterminator='\n')
		out.writerow(FIELDS)
		for row in sorted(rows): out.writerow(row + rows[row])
	print(f'{len(rows)} forms, {len({r[0] for r in rows})} names')


CONDITIONS = {'b': ['c', 'nae'], 'ae': ['nb', 'nc'], 'e': ['z'], 'ne': ['nz'], 'be': ['na'], 'a': ['nbe'],
              'p': ['pe'], 'np': ['po'], 'l': ['nge'], 'ge': ['nl'], 'le': ['ng'], 'g': ['nle']}
MODES = ['', 'w:', 'w&:', 'rw:']


def add_condition_aliases(names):
	for name in list(names):
		if not (match := re.fullmatch(r'(set|cmov|cmp(?=\w+xadd))(n?[abceglopsz]e?)([wlq]?|xadd)', name)): continue
		for alias in CONDITIONS.get(match[2], []): names.setdefault(match[1] + alias + match[3], names[name])


def add_conversion_aliases(names):
	"""LLVM only uses a suffix in names like cvtsi2sdq for memory, but it's also valid for registers, and in cvtsd2siq."""
	for name in list(names):
		if not re.fullmatch(r'v?cvtu?si2s[dsh]|v?cvtt?s[dsh]2u?si', name): continue
		for row in names[name]: names[name + ('q' if 'r64' in row['operands'] else 'l')].append(row)


def add_operand_aliases(names):
	"""The assembler also accepts test with the operands swapped, and imul with a constant and a single register."""
	for suffix, bits in ('b', 8), ('w', 16), ('l', 32), ('q', 64):
		arch = 'x64' if bits == 64 else 'both'
		names['test' + suffix].append({'arch': arch, 'operands': f'r{bits}, mem', 'clobbers': 'cc'})
		if bits == 8: continue
		names['imul' + suffix].append({'arch': arch, 'operands': f'rw:r{bits}, ' + ('immi32' if bits == 64 else f'imm{bits}'), 'clobbers': 'cc'})


def merge_operand(operands):
	"""Merges one operand of several forms. The mode is the one that is safe for all of them."""
	kinds, modes = set(), set()
	for op in operands:
		mode, _, kind = op.rpartition(':')
		modes.add(mode + ':' if mode else '')
		kinds.add(kind)
	if '' in modes and len(modes) > 1: raise ValueError(f'both read and written: {operands}')
	regs = {f'r{8 if k[1:] in ("al", "cl") else 64 if k[1] == "r" else 32 if k[1] == "e" else 16}': k for k in kinds if k[0] == '$'}
	kinds -= {fixed for size, fixed in regs.items() if size in kinds}
	widest = max((int(k.lstrip('imu')) for k in kinds if k.startswith('imm')), default=0)
	kinds = {k for k in kinds if not k.startswith('imm') or int(k.lstrip('imu')) == widest}
	order = lambda k: (['$', 'r', 'f', 'v', 'c', 'm', 'i'].index(k[0]), int(re.sub(r'\D', '', k) or 0), k)
	return max(modes, key=MODES.index) + '/'.join(sorted(kinds, key=order))


def merge_forms(rows):
	"""Returns the arguments and clobbers for each operand count."""
	by_count = collections.defaultdict(list)
	for row in rows:
		operands = row['operands'].split(', ') if row['operands'] else []
		by_count[len(operands)].append((operands, row['clobbers'].split()))
	result = {}
	for count, forms in sorted(by_count.items()):
		args = ', '.join(merge_operand(column) for column in zip(*(f[0] for f in forms)))
		result[count] = args, tuple(sorted({c for f in forms for c in f[1]}))
	return result


def without_r64(args):
	# The compiler removes these on 32 bit x86.
	return ', '.join(op.replace('/r64', '').replace('r64/', '').replace('r64', '') for op in args.split(', '))


def quoted(args):
	return f'"{args}"' if args else 'NULL'


def mask_name(clobbers):
	return '_'.join(clobbers or ('no',)) + '_mask'


def write_lists(f, lines, indent):
	for (params, clobbers), names in sorted(lines.items(), key=lambda item: item[1]):
		text = ', '.join([*(f'"{name}"' for name in names), 'NULL'])
		start = f'{indent}reg_instr_list(target, {mask_name(clobbers)}, {params}, (const char *[]) {{'
		if len(start + text) <= 120:
			f.write(f'{start} {text} }});\n')
			continue
		f.write(start + '\n')
		f.write(textwrap.fill(text, 120, initial_indent=indent + '\t', subsequent_indent=indent + '\t') + ' });\n')


ARCH_TYPES = {'x64': 'X86_64', 'rv64': 'RISCV64'}


def write_table(output, names, target, comments, has_arch=None, arches=(None, None), given_masks=()):
	"""Writes the table. The rows may be limited to the first or second of the arches, which are told apart by has_arch."""
	common, first_only, second_only = lists = [collections.defaultdict(list) for _ in range(3)]
	for name in sorted(names):
		first = merge_forms(r for r in names[name] if r.get('arch') != arches[1] or not has_arch)
		second = merge_forms(r for r in names[name] if r.get('arch') != arches[0]) if has_arch else first
		for count in sorted(first.keys() | second.keys()):
			args1, clobbers1 = first.get(count) or second[count]
			args2, clobbers2 = second.get(count) or first[count]
			clobbers = clobbers1 if set(clobbers1) == set(clobbers2) else tuple(sorted({*clobbers1, *clobbers2}))
			params = quoted(args1) if args2 in (args1, without_r64(args1)) or count not in first or count not in second \
				else f'{has_arch} ? {quoted(args1)} : {quoted(args2)}'
			lines = common if count in first and count in second else first_only if count in first else second_only
			lines[params, clobbers].append(name)
	masks = {clobbers for lines in lists for _, clobbers in lines}
	with open(output, 'w') as f:
		for comment in comments: f.write(f'// {comment}\n')
		parameters = ''.join(f', Clobbers {mask}' for mask in given_masks)
		f.write(f'\nstatic void init_asm_{target}_generated(PlatformTarget *target{parameters})\n{{\n')
		if has_arch: f.write(f'\tbool {has_arch} = target->arch == ARCH_TYPE_{ARCH_TYPES[arches[0]]};\n')
		f.write('\tClobbers no_mask = { .mask[0] = 0 };\n')
		for clobbers in sorted(masks - {()}):
			if mask_name(clobbers) in given_masks: continue
			f.write(f'\tClobbers {mask_name(clobbers)} = clobbers_make({", ".join(f"{target.upper()}_{c.upper()}" for c in clobbers)}, -1);\n')
		f.write('\n')
		write_lists(f, common, '\t')
		for condition, lines in ((has_arch, first_only), (f'!{has_arch}', second_only)):
			if not lines: continue
			f.write(f'\tif ({condition})\n\t{{\n')
			write_lists(f, lines, '\t\t')
			f.write('\t}\n')
		f.write('}\n')
	print(f'{sum(len(n) for l in lists for n in l.values())} entries in {sum(map(len, lists))} lists, {len(names)} names')


def read_csv(path, skip):
	names = collections.defaultdict(list)
	with open(path, newline='') as f:
		for row in csv.DictReader(f):
			if row['name'] not in skip: names[row['name']].append(row)
	return names


def generate(args):
	names = read_csv(args.csv, HAND_WRITTEN)
	add_condition_aliases(names)
	add_conversion_aliases(names)
	add_operand_aliases(names)
	write_table(args.output, names, 'x86', ['Generated by scripts/tools/asm_x86.py from x86_instructions.csv, do not edit.',
		'The data is from Intel XED (Apache 2.0), by way of https://uops.info/xml.html.'], 'is_x64', ('x64', 'x86'))


def main():
	parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
	commands = parser.add_subparsers(required=True)
	command = commands.add_parser('csv')
	command.add_argument('xml')
	command.add_argument('csv')
	command.add_argument('--llvm-mc', default='llvm-mc')
	command.set_defaults(run=create_csv)
	command = commands.add_parser('generate')
	command.add_argument('csv')
	command.add_argument('output')
	command.set_defaults(run=generate)
	args = parser.parse_args()
	args.run(args)


if __name__ == '__main__': main()
