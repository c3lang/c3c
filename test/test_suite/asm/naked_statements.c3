// #target: macos-x64
module test;

int global;

macro asm_macro() { asm { ret; } }

fn void local() @naked
{
	int x; // #error: '@naked' functions may only contain asm statements
}

fn void assign() @naked
{
	global = 1; // #error: '@naked' functions may only contain asm statements
}

fn void block() @naked
{
	{ asm { ret; } } // #error: '@naked' functions may only contain asm statements
}

fn void branch() @naked
{
	if (global) asm { ret; } // #error: '@naked' functions may only contain asm statements
}

fn void defers() @naked
{
	defer asm { ret; } // #error: '@naked' functions may only contain asm statements
}

fn void macro_call() @naked
{
	asm_macro(); // #error: '@naked' functions may only contain asm statements
}

fn void panics() @naked
{
	asm { ret; }
	unreachable(); // #error: '@naked' functions may only contain asm statements
}

fn void in_ct_for() @naked
{
	$for var $i = 0; $i < 2; $i++:
		global = $i; // #error: '@naked' functions may only contain asm statements
	$endfor
}
