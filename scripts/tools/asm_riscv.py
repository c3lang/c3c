#!/usr/bin/env python3
"""Creates the table of RISC-V inline asm instructions.

  llvm-tblgen --dump-json -I llvm/include -I llvm/lib/Target/RISCV llvm/lib/Target/RISCV/RISCV.td -o riscv.json
  asm_riscv.py csv riscv.json riscv_instructions.csv
  asm_riscv.py generate riscv_instructions.csv src/compiler/asm/riscv_instructions.h

The data is from LLVM (Apache 2.0 with LLVM exceptions), without vendor extensions, experimental extensions and compressed instructions.
The CSV has one row for each form of an instruction, with the operands in the order that C3 uses, which is the same as in the manual.
"""
import argparse, collections, csv, json, re

from asm_x86 import read_csv, write_table

FIELDS = ['name', 'arch', 'operands', 'clobbers', 'extensions']
# These jump, may change more than the data says or accept more, so they are only valid if they are in asm_riscv.c.
HAND_WRITTEN = {'li', 'jalr', 'jr', 'ret', 'ecall', 'ebreak', 'mret', 'csrw', 'csrr', 'csrrw', 'csrrs', 'csrrc', 'csrrwi', 'csrrsi', 'csrrci'}
# Not tracked by the compiler.
UNTRACKED = {'VL', 'VTYPE', 'VXSAT', 'SSP', 'FRM', 'FFLAGS'}
IMM_SIZES = [5, 6, 8, 12, 16, 20, 32, 64]


class Unsupported(Exception):
	pass


def operand_class(name, arch):
	if name in ('GPR', 'GPRNoX0', 'BasePtr'): return 'r64'
	if name == 'GPRMemZeroOffset': return 'mem'
	if match := re.fullmatch(r'FPR(16|32|64|128)', name): return 'f' + match[1]
	if re.fullmatch(r'VR(M[248])?', name): return 'v128'
	if name == 'VMaskCarryInOp': return '$v0'
	if name.startswith('uimmlog2xlen'): return 'immu5' if arch == 'rv32' else 'immu6'
	if name == 'VTypeIOp10' or name == 'VTypeIOp11': return 'immu12'
	if match := re.fullmatch(r'([us])imm(\d+)(_lo|_lui|_auipc|_plus1|nonzero)?', name):
		bits = int(match[2]) + (match[3] == '_plus1')
		return f'imm{"i" if match[1] == "s" else "u"}{min(size for size in IMM_SIZES if size >= bits)}'
	raise Unsupported('operand ' + name)


def flatten(dag):
	return [(name, arg.get('def', '?') if isinstance(arg, dict) else '?') for arg, name in dag['args']]


def split_operands(record):
	"""Returns the operands of an instruction as (name, class, mode), first the outputs and then the inputs."""
	outs, ins = flatten(record['OutOperandList']), flatten(record['InOperandList'])
	constraints = [c.strip() for c in record['Constraints'].split(',') if c]
	early = {c.split()[1][1:] for c in constraints if c.startswith('@earlyclobber')}
	tied = set()
	for c in constraints:
		if '=' in c: tied.update(x.strip()[1:] for x in c.split('='))
	return [(n, k, 'rw:' if n in tied else 'w&:' if n in early else 'w:') for n, k in outs] + [(n, k, 'rw:' if n in tied else '') for n, k in ins]


def convert(record, text, operands, arch):
	"""The operands have the name used in the text."""
	name, _, text = text.replace(' ', '\t', 1).partition('\t')
	found = collections.defaultdict(list)
	for op, kind, mode in operands: found[op].append((kind, mode))
	# The mask and the rounding mode are optional.
	for optional in 'vm', 'frm':
		if found.get(optional, [('', '')])[0][0] in ('VMaskOp', 'frmarg', 'frmarglegacy'): text = text.replace(f'${optional}', '')
	result = []
	has_vector = any(kind.startswith('VR') for kind, _ in sum(found.values(), []))
	writes_vector = any(mode and kind.startswith('VR') for kind, mode in sum(found.values(), []))
	for part in filter(None, (p.strip() for p in text.split(','))):
		if re.fullmatch(r'(\$\{?\w+\}?)?\(\$\{?\w+\}?\)', part): kinds = {('mem', '')}
		elif match := re.fullmatch(r'\$\{?(\w+)\}?', part): kinds = {(operand_class(kind, arch), mode) for kind, mode in found.get(match[1], [('?', '')])}
		else: raise Unsupported('fixed text')
		if len({kind for kind, _ in kinds}) != 1: raise Unsupported('several kinds')
		kind = min(kinds)[0]
		# The size of a float used by a vector instruction depends on vtype.
		if kind == 'f32' and has_vector: kind = 'f16' if 'bf16' in name else 'f16/f32' if name.startswith('vfw') else 'f16/f32/f64'
		modes = {mode for _, mode in kinds}
		mode = 'rw:' if len(modes) > 1 else modes.pop()
		if kind == 'mem':
			# These don't change the contents, but may store according to LLVM.
			reads, writes = record['mayLoad'], record['mayStore'] and not name.startswith(('prefetch', 'cbo.clean', 'cbo.flush'))
			mode = 'rw:' if reads and writes else 'w:' if writes else ''
		result.append(mode + kind)
	clobbers = {d['def'] for d in record['Defs']} - UNTRACKED
	if clobbers: raise Unsupported('clobbers')
	# With register groups up to eight registers are written.
	return name, arch, ', '.join(result), 'v' if writes_vector else ''


def create_csv(args):
	with open(args.json) as f: data = json.load(f)
	experimental = set(data['!instanceof']['RISCVExperimentalExtension'])

	def is_included(record):
		for predicate in record['Predicates']:
			condition = data[predicate['def']].get('AssemblerCondDag') or {'args': [], 'printable': ''}
			features = [a[0]['def'] for a in condition['args'] if a[0] and 'def' in a[0]]
			unwanted = [f for f in features if f in experimental or 'Vendor' in f or f.endswith('inx') or f.endswith('XAIFET')]
			if unwanted and (len(unwanted) == len(features) or 'any_of' not in condition['printable']): return False
		return True

	def arch_of(*records):
		predicates = {p['def'] for r in records for p in r['Predicates']}
		return 'rv32' if 'IsRV32' in predicates else 'rv64' if 'IsRV64' in predicates else 'both'

	rows, skipped = {}, collections.defaultdict(set)

	def add(record, text, operands, arch, predicates):
		name = re.split(r'[\t ]', text)[0]
		if name.startswith(('c.', 'cm.')): return
		try:
			if re.search(r'\.\d', name): raise Unsupported('number in the name')
			if record['isBranch'] or record['isCall'] or record['isReturn']: raise Unsupported('branch')
			extensions = ' '.join(p['def'].removeprefix('Has').removeprefix('StdExt') for p in predicates if p['def'][:4] != 'IsRV')
			# The size of a shift depends on the arch.
			for arch in ('rv64', 'rv32') if arch == 'both' and any(k.startswith('uimmlog2xlen') for _, k, _ in operands) else (arch,):
				rows.setdefault(convert(record, text, operands, arch), extensions)
		except Unsupported as e:
			skipped[str(e)].add(name)

	for key in data['!instanceof']['Instruction']:
		record = data[key]
		if record['Namespace'] != 'RISCV' or record['isCodeGenOnly'] or not record['AsmString'] or not is_included(record): continue
		add(record, record['AsmString'], split_operands(record), arch_of(record), record['Predicates'])
	for key in data['!instanceof']['InstAlias']:
		alias = data[key]
		record = data[alias['ResultInst']['operator']['def']]
		if record['Namespace'] != 'RISCV' or record['isPseudo'] or not is_included(record) or not is_included(alias): continue
		real = split_operands(record)
		given = flatten(alias['ResultInst'])
		# Tied inputs aren't always repeated in the alias.
		if len(real) != len(given):
			skipped['alias with another operand count'].add(alias['AsmString'].split(' ')[0])
			continue
		operands = [(name, kind, mode) for (name, _), (_, kind, mode) in zip(given, real) if name]
		add(record, alias['AsmString'], operands, arch_of(record, alias), alias['Predicates'] or record['Predicates'])
	print('Skipped:')
	for reason, names in sorted(skipped.items()): print(f'  {reason}: {" ".join(sorted(names - {r[0] for r in rows}))}')
	with open(args.csv, 'w', newline='') as f:
		out = csv.writer(f, lineterminator='\n')
		out.writerow(FIELDS)
		for row in sorted(rows): out.writerow(row + (rows[row],))
	print(f'{len(rows)} forms, {len({r[0] for r in rows})} names')


def generate(args):
	names = read_csv(args.csv, HAND_WRITTEN)
	write_table(args.output, names, 'riscv', ['Generated by scripts/tools/asm_riscv.py from riscv_instructions.csv, do not edit.',
		'The data is from LLVM (Apache 2.0 with LLVM exceptions).'], 'is_rv64', ('rv64', 'rv32'), ['v_mask'])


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
