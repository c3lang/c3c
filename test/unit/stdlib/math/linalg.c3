module linalg_test @test;
import std::math, std::math::linalg;

macro void approx(double[] x, double[] expected, double delta = 1e-9)
{
	assert(x.len == expected.len, "Length mismatch %d vs %d", x.len, expected.len);
	foreach (i, v : x) test::eq_approx(v, expected[i], delta: delta);
}

fn void solve_square()
{
	@pool()
	{
		// x + y = 3, x - y = 1
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 1, 1, 1, -1 }, 2, { 3, 1 })!!;
		assert(sol.rank == 2);
		approx(sol.x, { 2, 1 });
		assert(sol.residual.len == 0);
	};
}

fn void solve_square_3x3()
{
	@pool()
	{
		// 2x + y - z = 8, -3x - y + 2z = -11, -2x + y + 2z = -3 => (2, 3, -1)
		double[] a = { 2, 1, -1, -3, -1, 2, -2, 1, 2 };
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, a, 3, { 8, -11, -3 }, calculate_residual: true, strict: true)!!;
		assert(sol.rank == 3);
		approx(sol.x, { 2, 3, -1 });
		approx(sol.residual, { 0, 0, 0 });
	};
}

fn void solve_needs_pivoting()
{
	@pool()
	{
		// y = 2, x = 3
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 0, 1, 1, 0 }, 2, { 2, 3 })!!;
		assert(sol.rank == 2);
		approx(sol.x, { 3, 2 });
	};
}

fn void solve_does_not_modify_input()
{
	@pool()
	{
		double[4] a = { 4, 3, 6, 3 };
		double[2] b = { 10, 12 };
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, &a, 2, &b)!!;
		approx(sol.x, { 1, 2 });
		assert(a == { 4, 3, 6, 3 });
		assert(b == { 10, 12 });
	};
}

fn void solve_overdetermined_consistent()
{
	@pool()
	{
		// Line c0 + c1 * t through (0, 1), (1, 2), (2, 3)
		double[] a = { 1, 0, 1, 1, 1, 2 };
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, a, 2, { 1, 2, 3 }, calculate_residual: true)!!;
		assert(sol.rank == 2);
		approx(sol.x, { 1, 1 });
		approx(sol.residual, { 0, 0, 0 });
	};
}

fn void solve_overdetermined_least_squares()
{
	@pool()
	{
		// x = 1, x = 3 => x = 2, residual (1, -1)
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 1, 1 }, 1, { 1, 3 }, calculate_residual: true)!!;
		assert(sol.rank == 1);
		approx(sol.x, { 2 });
		approx(sol.residual, { 1, -1 });

		// Fit c0 + c1 * t to (0, 0), (1, 1), (2, 1), (3, 2): c0 = 0.1, c1 = 0.6
		double[] a = { 1, 0, 1, 1, 1, 2, 1, 3 };
		sol = linalg::solve{double}(tmem, a, 2, { 0, 1, 1, 2 }, calculate_residual: true)!!;
		assert(sol.rank == 2);
		approx(sol.x, { 0.1, 0.6 });
		approx(sol.residual, { 0.1, -0.3, 0.3, -0.1 });
	};
}

fn void solve_underdetermined_min_norm()
{
	@pool()
	{
		// x + y = 2 => minimum norm (1, 1)
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 1, 1 }, 2, { 2 }, calculate_residual: true)!!;
		assert(sol.rank == 1);
		approx(sol.x, { 1, 1 });
		approx(sol.residual, { 0 });

		// x + 2y + 3z = 14 => (1, 2, 3)
		sol = linalg::solve{double}(tmem, { 1, 2, 3 }, 3, { 14 })!!;
		assert(sol.rank == 1);
		approx(sol.x, { 1, 2, 3 });

		// x + y + z = 3, x - y = 0 => (1, 1, 1)
		sol = linalg::solve{double}(tmem, { 1, 1, 1, 1, -1, 0 }, 3, { 3, 0 })!!;
		assert(sol.rank == 2);
		approx(sol.x, { 1, 1, 1 });
	};
}

fn void solve_rank_deficient_square()
{
	@pool()
	{
		// x + 2y = 3 twice (scaled) => minimum norm 3/5 * (1, 2)
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 1, 2, 2, 4 }, 2, { 3, 6 }, calculate_residual: true)!!;
		assert(sol.rank == 1);
		approx(sol.x, { 0.6, 1.2 });
		approx(sol.residual, { 0, 0 });

		// Rank 2 of 3: third row is the sum of the first two.
		double[] a = { 1, 0, 0, 0, 1, 0, 1, 1, 0 };
		sol = linalg::solve{double}(tmem, a, 3, { 1, 2, 3 })!!;
		assert(sol.rank == 2);
		approx(sol.x, { 1, 2, 0 });
	};
}

fn void solve_inconsistent_rank_deficient()
{
	@pool()
	{
		// x + y = 1, x + y = 3 => best fit x + y = 2, minimum norm (1, 1)
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 1, 1, 1, 1 }, 2, { 1, 3 }, calculate_residual: true)!!;
		assert(sol.rank == 1);
		approx(sol.x, { 1, 1 });
		approx(sol.residual, { 1, -1 });
	};
}

fn void solve_zero_matrix()
{
	@pool()
	{
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 0, 0, 0, 0 }, 2, { 1, 2 }, calculate_residual: true)!!;
		assert(sol.rank == 0);
		approx(sol.x, { 0, 0 });
		approx(sol.residual, { -1, -2 });
	};
}

fn void solve_strict()
{
	@pool()
	{
		test::@error(linalg::solve{double}(tmem, { 1, 2, 2, 4 }, 2, { 3, 6 }, strict: true), linalg::SINGULAR);
		test::@error(linalg::solve{double}(tmem, { 1, 1 }, 2, { 2 }, strict: true), linalg::SINGULAR);
		// Overdetermined with full column rank is fine.
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, { 1, 1 }, 1, { 1, 3 }, strict: true)!!;
		approx(sol.x, { 2 });
	};
}

fn void solve_tolerance()
{
	@pool()
	{
		// Nearly singular: rank 2 by default, rank 1 with a large tolerance.
		double[] a = { 1, 1, 1, 1 + 1e-10 };
		LinearSystemSolution{double} sol = linalg::solve{double}(tmem, a, 2, { 2, 2 })!!;
		assert(sol.rank == 2);
		approx(sol.x, { 2, 0 }, 1e-5);
		sol = linalg::solve{double}(tmem, a, 2, { 2, 2 }, tol: 1e-6)!!;
		assert(sol.rank == 1);
		approx(sol.x, { 1, 1 }, 1e-6);
	};
}

fn void solve_vector_rhs()
{
	@pool()
	{
		// Two right hand sides at once: (3, 1) and (5, -1)
		double[<2>][] b = { { 3, 5 }, { 1, -1 } };
		LinearSystemSolution{double[<2>]} sol = linalg::solve{double[<2>]}(tmem, { 1, 1, 1, -1 }, 2, b, calculate_residual: true)!!;
		assert(sol.rank == 2);
		approx(&&(double[2])sol.x[0], { 2, 2 });
		approx(&&(double[2])sol.x[1], { 1, 3 });
		approx(&&(double[2])sol.residual[0], { 0, 0 });
		approx(&&(double[2])sol.residual[1], { 0, 0 });
	};
}

fn void linear_system_add_and_free()
{
	LinearSystem{double} s;
	s.init(mem);
	defer s.free();
	s.add({ 2, 1, -1 }, 8);
	s.add({ -3, -1, 2 }, -11);
	s.add({ -2, 1, 2 }, -3);
	assert(s.cols == 3);
	assert(s.rhs.len() == 3);
	LinearSystemSolution{double} sol = s.solve(mem, calculate_residual: true)!!;
	defer sol.free();
	assert(sol.rank == 3);
	approx(sol.x, { 2, 3, -1 });
	approx(sol.residual, { 0, 0, 0 });
	// Solving again gives the same result: the system is untouched.
	LinearSystemSolution{double} sol2 = s.solve(mem)!!;
	defer sol2.free();
	approx(sol2.x, { 2, 3, -1 });
}

fn void linear_system_solution_free_clears()
{
	LinearSystemSolution{double} sol = linalg::solve{double}(mem, { 1, 0, 0, 1 }, 2, { 1, 2 }, calculate_residual: true)!!;
	approx(sol.x, { 1, 2 });
	sol.free();
	assert(sol.x.len == 0 && sol.residual.len == 0 && sol.rank == 0);
}

fn void reduce_determined()
{
	@pool()
	{
		LinearSystem{double} s;
		s.init_with_array(tmem, { 2, 1, -1, -3, -1, 2, -2, 1, 2 }, 3, { 8, -11, -3 });
		ReducedLinearSystem{double} red = s.reduce(tmem);
		assert(red.rows == 3 && red.cols == 3 && red.rank == 3);
		for (int i = 0; i < 3; i++)
		{
			assert(red.is_determined(i));
			assert(red.pivot_row[i] >= 0);
		}
		test::eq_approx(red.get(0)!!, 2, delta: 1e-9);
		test::eq_approx(red.get(1)!!, 3, delta: 1e-9);
		test::eq_approx(red.get(2)!!, -1, delta: 1e-9);
		// The system itself is untouched.
		assert(s.coeffs[0] == 2 && s.rhs[0] == 8);
	};
}

fn void reduce_needs_pivoting()
{
	@pool()
	{
		LinearSystem{double} s;
		s.init_with_array(tmem, { 0, 1, 1, 0 }, 2, { 2, 3 });
		ReducedLinearSystem{double} red = s.reduce(tmem);
		assert(red.rank == 2);
		test::eq_approx(red.get(0)!!, 3, delta: 1e-12);
		test::eq_approx(red.get(1)!!, 2, delta: 1e-12);
	};
}

fn void reduce_partially_determined()
{
	@pool()
	{
		// x + y = 2, z = 3: z is fixed, x and y are not.
		LinearSystem{double} s;
		s.init_with_array(tmem, { 1, 1, 0, 0, 0, 1 }, 3, { 2, 3 });
		ReducedLinearSystem{double} red = s.reduce(tmem);
		assert(red.rank == 2);
		assert(!red.is_determined(0));
		assert(!red.is_determined(1));
		assert(red.is_determined(2));
		assert(red.pivot_row[1] == -1);
		test::@error(red.get(0), linalg::SINGULAR);
		test::@error(red.get(1), linalg::SINGULAR);
		test::eq_approx(red.get(2)!!, 3, delta: 1e-12);
	};
}

fn void reduce_zero_column()
{
	@pool()
	{
		// y never appears.
		LinearSystem{double} s;
		s.init_with_array(tmem, { 2, 0, 4, 0 }, 2, { 4, 8 });
		ReducedLinearSystem{double} red = s.reduce(tmem);
		assert(red.rank == 1);
		assert(red.is_determined(0));
		assert(red.pivot_row[1] == -1);
		assert(!red.is_determined(1));
		test::eq_approx(red.get(0)!!, 2, delta: 1e-12);
	};
}

fn void reduce_overdetermined()
{
	@pool()
	{
		// Three consistent equations in two unknowns.
		LinearSystem{double} s;
		s.init(tmem);
		s.add({ 1, 1 }, 3);
		s.add({ 1, -1 }, 1);
		s.add({ 2, 1 }, 5);
		ReducedLinearSystem{double} red = s.reduce(tmem);
		assert(red.rows == 3 && red.rank == 2);
		test::eq_approx(red.get(0)!!, 2, delta: 1e-12);
		test::eq_approx(red.get(1)!!, 1, delta: 1e-12);
	};
}

fn void reduce_tolerance()
{
	@pool()
	{
		LinearSystem{double} s;
		s.init_with_array(tmem, { 1, 1, 1, 1 + 1e-10 }, 2, { 2, 2 });
		assert(s.reduce(tmem).rank == 2);
		ReducedLinearSystem{double} red = s.reduce(tmem, tol: 1e-6);
		assert(red.rank == 1);
		assert(red.tol == 1e-6);
		assert(!red.is_determined(0));
		assert(!red.is_determined(1));
	};
}

fn void reduce_vector_rhs_and_free()
{
	LinearSystem{double[<2>]} s;
	s.init(mem);
	defer s.free();
	s.add({ 1, 1 }, { 3, 5 });
	s.add({ 1, -1 }, { 1, -1 });
	ReducedLinearSystem{double[<2>]} red = s.reduce(mem);
	double[<2>] x = red.get(0)!!;
	double[<2>] y = red.get(1)!!;
	approx(&&(double[2])x, { 2, 2 });
	approx(&&(double[2])y, { 1, 3 });
	red.free();
	assert(red.a.len == 0 && red.rank == 0);
}
