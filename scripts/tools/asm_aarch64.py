#!/usr/bin/env python3
"""Creates the table of AArch64 inline asm instructions.

  llvm-tblgen --dump-json -I llvm/include -I llvm/lib/Target/AArch64 llvm/lib/Target/AArch64/AArch64.td -o aarch64.json
  asm_aarch64.py csv aarch64.json aarch64_instructions.csv
  asm_aarch64.py generate aarch64_instructions.csv src/compiler/asm/aarch64_instructions.h

The data is from LLVM (Apache 2.0 with LLVM exceptions).
The CSV has one row for each form of an instruction, with the operands in the order that C3 uses, which is the same as in the manual.
"""
import argparse, collections, csv, json, re

from asm_x86 import mask_name, merge_forms, quoted, write_lists

FIELDS = ['name', 'operands', 'clobbers', 'features']
# These both read and write the memory. LLVM's own flags are wrong for some of them, and say that ldxr writes.
ATOMICS = re.compile(r'(cas|swp|rcw\w*|(?:ld|st)t?(add|clr|eor|set|smax|smin|umax|umin|fadd|fmax|fmin|fmaxnm|fminnm|bfadd|bfmax|bfmin|bfmaxnm|bfminnm))\w*')
# These may change more than the data says, so they are only valid if they are in asm_aarch64.c.
HAND_WRITTEN = {'svc', 'hvc', 'smc', 'smstart', 'smstop', 'texit'}
# The status can't share a register with the inputs, which LLVM doesn't say for all of them.
STORE_EXCLUSIVE = re.compile(r'stl?t?x[rp]')
IMM_SIZES = [5, 6, 8, 12, 16, 20, 32, 64]


class Unsupported(Exception):
	pass


def operand_class(name):
	if re.fullmatch(r'GPR64(sp|z|common|sp0|noip|arg|tcGPR64)?', name): return 'r64'
	if re.fullmatch(r'GPR32(sp|z|common|arg)?', name): return 'r32'
	if match := re.fullmatch(r'FPR(8|16|32|64|128)(Op|_lo)?', name): return 'f' + match[1]
	if match := re.fullmatch(r'V(64|128)(_lo|_0to7)?', name): return 'v' + match[1]
	if match := re.fullmatch(r'(?:t?imm|uimm)(?:32_|64_)?0_(\d+)(?:_\w+)?|uimm(\d+)(?:_\w+)?', name):
		bits = int(match[2]) if match[2] else int(match[1]).bit_length()
		return f'immu{min(size for size in IMM_SIZES if size >= bits)}'
	# The shift or extension is optional.
	if match := re.fullmatch(r'(?:arith|logical)_shifted_reg(32|64)', name): return 'r' + match[1]
	if re.fullmatch(r'addsub_shifted_imm(32|64)(_neg)?', name): return 'immu12'
	if re.fullmatch(r'logical_imm(32|64)', name): return 'imm64'
	if match := re.fullmatch(r'vecshift([LR])(8|16|32|64)(Narrow)?', name): return 'immu5' if int(match[2]) <= 16 or match[2] == '32' and match[1] == 'L' else 'immu6' if match[2] == '32' or match[1] == 'L' else 'immu8'
	raise Unsupported('operand ' + name)


def flatten(dag):
	"""Operands of several parts, like a register with a shift, have the parts in their own list."""
	result = {}
	for arg, name in dag['args']:
		result[name] = arg.get('def') or arg.get('operator', {}).get('def') or '?' if arg else '?'
	return result


def convert(record):
	outs, ins = flatten(record['OutOperandList']), flatten(record['InOperandList'])
	text = re.sub(r'\{([^{}|]*)\|[^{}]*\}|\{(\t[^{}]*)\}', r'\1\2', record['AsmString'])
	name, _, text = text.partition('\t')
	name = name.strip()
	if '$' in name: raise Unsupported('part of the name')
	if '!' in text or re.search(r'\],', text): raise Unsupported('changed address')
	if '{' in text: raise Unsupported('register list')
	constraints = record['Constraints'].split(',') if record['Constraints'] else []
	early = {c.split()[1][1:] for c in constraints if c.strip().startswith('@earlyclobber')}
	tied = {}
	for c in constraints:
		if '=' not in c: continue
		a, b = (x.strip()[1:] for x in c.split('='))
		tied[a], tied[b] = b, a
	operands, printed = [], set()
	for part in re.findall(r'\[[^\]]*\]|[^,\[\]]+', text):
		part = part.strip()
		if not part: continue
		names = re.findall(r'\$\{?(\w+)', part)
		printed.update(names)
		if part[0] == '[':
			if not names or operand_class(ins.get(names[0], '?')) != 'r64': raise Unsupported('address')
			reads, writes = (True, True) if ATOMICS.fullmatch(name) else (name[:2] == 'ld', name[:2] != 'ld')
			operands.append(('rw:' if reads and writes else 'w:' if writes else '') + 'mem')
			continue
		if re.fullmatch(r'#\d+', part):
			# The assembler checks the value.
			operands.append('immu8')
			continue
		match = re.fullmatch(r'\$(\w+)(\.\d+[bhsdq])?', part)
		if not match: raise Unsupported('lane' if names and re.search(r'\.[bhsd]\$', part) else 'fixed text')
		op = match[1]
		kind = operand_class(outs.get(op) or ins.get(op, '?'))
		mode = 'rw:' if op in outs and tied.get(op) in ins or op in ins and tied.get(op) in outs else 'w:' if op in outs else ''
		if mode == 'w:' and (op in early or STORE_EXCLUSIVE.match(name)): mode = 'w&:'
		operands.append(mode + kind)
	if missing := [op for op in outs if op not in printed and tied.get(op) not in printed]: raise Unsupported(f'output {missing} is not printed')
	return name, ', '.join(operands), clobbers(record), features(record)


def clobbers(record):
	return ' '.join(sorted({'NZCV': 'cc', 'LR': 'r30'}.get(d['def'], d['def'].lower().replace('x', 'r')) for d in record['Defs']))


def features(record):
	return ' '.join(p['def'].removeprefix('Has') for p in record['Predicates'])


def create_csv(args):
	with open(args.json) as f: data = json.load(f)
	rows, skipped, names = {}, collections.Counter(), collections.defaultdict(set)
	for key in data['!instanceof']['Instruction']:
		record = data[key]
		if record['Namespace'] != 'AArch64' or record['isPseudo'] or record['isCodeGenOnly'] or not record['AsmString']: continue
		if re.search('SVE|SME', ' '.join(p['def'] for p in record['Predicates'])) and 'NEON' not in str(record['Predicates']):
			skipped['SVE and SME'] += 1
			continue
		name = re.split(r'[\t{ ]', record['AsmString'])[0]
		try:
			if record['isBranch'] or record['isCall'] or record['isReturn']: raise Unsupported('branch')
			row = convert(record)
			rows.setdefault(row[:3], row[3])
		except Unsupported as e:
			skipped[str(e)] += 1
			names[str(e)].add(name)
	# Names without operands, like yield and paciasp.
	for key in data['!instanceof']['InstAlias']:
		alias = data[key]
		record = data[alias['ResultInst']['operator']['def']]
		if not re.fullmatch(r'[a-z]\w*', alias['AsmString']) or record['Namespace'] != 'AArch64': continue
		if record['isBranch'] or record['isCall'] or record['isReturn'] or re.search('SVE|SME', features(record)): continue
		rows.setdefault((alias['AsmString'], '', clobbers(record)), features(record))
	print('Skipped forms:')
	for reason, count in skipped.most_common(): print(f'  {count:5} {reason}  {" ".join(sorted(names[reason]))}')
	with open(args.csv, 'w', newline='') as f:
		out = csv.writer(f, lineterminator='\n')
		out.writerow(FIELDS)
		for row in sorted(rows): out.writerow(row + (rows[row],))
	print(f'{len(rows)} forms, {len({r[0] for r in rows})} names')


def add_aliases(names):
	"""These are aliases of other instructions, so they aren't in the data."""
	for bits in 32, 64:
		reg = f'r{bits}'
		for name in 'asr', 'lsl', 'lsr', 'ror': names[name].append({'operands': f'w:{reg}, {reg}, immu6', 'clobbers': ''})
		for name in 'smax', 'smin': names[name].append({'operands': f'w:{reg}, {reg}, immi8', 'clobbers': ''})
		names['mul'].append({'operands': f'w:{reg}, {reg}, {reg}', 'clobbers': ''})
		names['neg'].append({'operands': f'w:{reg}, {reg}', 'clobbers': ''})
	for name in 'smull', 'umull': names[name].append({'operands': 'w:r64, r32, r32', 'clobbers': ''})


def generate(args):
	with open(args.csv, newline='') as f: rows = list(csv.DictReader(f))
	names = collections.defaultdict(list)
	for row in rows: names[row['name']].append(row)
	add_aliases(names)
	lines = collections.defaultdict(list)
	for name in sorted(names.keys() - HAND_WRITTEN):
		for params, clobbers in merge_forms(names[name]).values(): lines[quoted(params), clobbers].append(name)
	with open(args.output, 'w') as f:
		f.write('// Generated by scripts/tools/asm_aarch64.py from aarch64_instructions.csv, do not edit.\n')
		f.write('// The data is from LLVM (Apache 2.0 with LLVM exceptions).\n\n')
		f.write('static void init_asm_aarch64_generated(PlatformTarget *target)\n{\n')
		f.write('\tClobbers no_mask = { .mask[0] = 0 };\n')
		for clobbers in sorted({c for _, c in lines} - {()}):
			f.write(f'\tClobbers {mask_name(clobbers)} = clobbers_make({", ".join("AARCH64_" + c.upper() for c in clobbers)}, -1);\n')
		f.write('\n')
		write_lists(f, lines, '\t')
		f.write('}\n')
	print(f'{sum(map(len, lines.values()))} entries in {len(lines)} lists, {len(names.keys() - HAND_WRITTEN)} names')


def main():
	parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
	commands = parser.add_subparsers(required=True)
	command = commands.add_parser('csv')
	command.add_argument('json')
	command.add_argument('csv')
	command.set_defaults(run=create_csv)
	command = commands.add_parser('generate')
	command.add_argument('csv')
	command.add_argument('output')
	command.set_defaults(run=generate)
	args = parser.parse_args()
	args.run(args)


if __name__ == '__main__': main()
