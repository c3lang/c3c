// Copyright (c) 2026 Christoffer Lerno. All rights reserved.
// Use of this source code is governed by the MIT license
// a copy of which can be found in the LICENSE_STDLIB file.
//
// Experimental module for solving linear equations.
//
// "Experimental" means no stability guarantees!
//
module std::math::linalg;
import std::collections::list;

faultdef SINGULAR;

struct LinearSystem <Rhs>
{
	List{double} coeffs;  // flat row major
	List{Rhs} rhs;        // one per equation, so rows == rhs.len()
	int cols;
}

fn void LinearSystem.init(&self, Allocator allocator)
{
	self.coeffs.init(allocator);
	self.rhs.init(allocator);
}

<*
 @require cols > 0 : "Columns must be 1 or more"
 @require b.len > 0 : "Right hand side may not be empty"
 @require a.len == (sz)b.len * cols : "The array must be the size of the rhs times the columns."
*>
fn void LinearSystem.init_with_array(&self, Allocator allocator, double[] a, int cols, Rhs[] b)
{
	self.coeffs.init_with_array(allocator, a);
	self.rhs.init_with_array(allocator, b);
	self.cols = cols;
}
<*
 @require row.len > 0 : "Row cannot be empty"
 @require !self.cols || row.len == self.cols : "Rows must all be the same length"
*>
fn void LinearSystem.add(&self, double[] row, Rhs value)
{
	if (self.cols == 0) self.cols = row.len;
	self.coeffs.push_all(row);
	self.rhs.push(value);
}

fn void LinearSystem.free(&self)
{
	self.coeffs.free();
	self.rhs.free();
}

struct LinearSystemSolution <Rhs>
{
	Rhs[] x;         // Solution (minimum-norm if rank < columns, least-squares if inconsistent)
	Rhs[] residual;  // A * x - b, one entry per equation
	int rank;        // Numerical rank of A
	Allocator mem;
}

fn void LinearSystemSolution.free(&self)
{
	alloc::free(self.mem, self.x);
	alloc::free(self.mem, self.residual);
	*self = {};
}

struct ReducedLinearSystem <Rhs>
{
	double[] a;          // Reduced coefficients, flat row major (rows * cols)
	Rhs[] b;             // Reduced right hand side, one entry per row
	int[] pivot_row;     // Per column: the row holding its pivot, or -1 if the column is free
	int rows;
	int cols;
	int rank;            // Number of pivots found
	double tol;          // Tolerance used for pivots and for is_determined
	Allocator mem;
}

fn void ReducedLinearSystem.free(&self)
{
	alloc::free(self.mem, self.a);
	alloc::free(self.mem, self.b);
	alloc::free(self.mem, self.pivot_row);
	*self = {};
}

<*
 Solve A * x = b in the least-squares / minimum-norm sense.

 Works for square, under- and overdetermined systems, and for
 rank-deficient matrices. Rhs only needs `Rhs + Rhs`, `Rhs - Rhs`,
 `Rhs * double` and a zero-initialized default value.

 Algorithm: column-pivoted Householder QR to find the rank, then a second
 orthogonal step on R (complete orthogonal decomposition) for minimum norm.

 @param allocator : "The allocator used to allocate data for the solution"
 @param a : "Matrix entries, row-major, a.len == b.len * cols"
 @param cols : "Number of unknowns"
 @param b : "Right hand side, one entry per equation"
 @param tol : "Pivot cutoff for rank detection. Negative: eps * max(rows, cols) * |R[0][0]|"
 @param strict : "Return SINGULAR instead of a best-fit result if rank < cols"
 @require cols > 0 : "Columns must be 1 or more"
 @require b.len > 0 : "Right hand side may not be empty"
 @require a.len == (sz)b.len * cols : "The array must be the size of the rhs times the columns."
*>
fn LinearSystemSolution{Rhs}? solve(Allocator allocator, double[] a, int cols, Rhs[] b,
	bool calculate_residual = false, double tol = -1, bool strict = false) <.LinearSystem>
{
	LinearSystem s;
	s.init_with_array(tmem, a, cols, b);
	return s.solve(allocator, calculate_residual, tol, strict);
}

<*
 Solve A * x = b in the least-squares / minimum-norm sense.

 Works for square, under- and overdetermined systems, and for
 rank-deficient matrices. Rhs only needs `Rhs + Rhs`, `Rhs - Rhs`,
 `Rhs * double` and a zero-initialized default value.

 Algorithm: column-pivoted Householder QR to find the rank, then a second
 orthogonal step on R (complete orthogonal decomposition) for minimum norm.

 @param tol : "Pivot cutoff for rank detection. Negative: eps * max(rows, cols) * |R[0][0]|"
 @param strict : "Return SINGULAR instead of a best-fit result if rank < cols"
*>
fn LinearSystemSolution{Rhs}? LinearSystem.solve(&self, Allocator allocator, bool calculate_residual = false, double tol = -1, bool strict = false)
{
	int m = (int)self.rhs.len();
	int n = self.cols;
	int len = m * n;
	LinearSystemSolution{Rhs} sol = { .mem = allocator, .x = alloc::new_array(allocator, Rhs, n), .residual = calculate_residual ? alloc::new_array(allocator, Rhs, m) : {}};
	defer catch sol.free();

	@pool()
	{
		// Work on a column major copy (the QR works column by column),
		// the caller's data is never modified.
		double[] r = alloc::new_array(tmem, double, len);
		Rhs[] c = alloc::new_array(tmem, Rhs, m);
		int[] perm = alloc::new_array(tmem, int, n);
		double[] v = alloc::new_array(tmem, double, m > n ? m : n);
		for (int i = 0; i < m; i++)
		{
			c[i] = self.rhs.entries[i];
			for (int j = 0; j < n; j++) r[j * m + i] = self.coeffs.entries[i * n + j];
		}
		foreach (int j, &p : perm) *p = j;

		sol.rank = factor_qr(r, m, n, c, perm, v, tol);
		int rank = sol.rank;

		// y holds the solution in the permuted column order.
		Rhs[] y = alloc::new_array(tmem, Rhs, n);
		Rhs zero = {};
		foreach (&e : y) *e = zero;

		// Reduce [R11 R12] to [T 0], T is rank x rank upper triangular.
		// Reflector i is stored in row i of r (columns rank..n) plus heads[i] and taus[i].
		double[] taus = alloc::new_array(tmem, double, rank);
		double[] heads = alloc::new_array(tmem, double, rank);
		reduce_to_triangular(r, m, n, rank, taus, heads, v);

		// Back substitution: T * y1 = c1, one column at a time.
		for (int j = rank - 1; j >= 0; j--)
		{
			y[j] = c[j] * (1.0 / r[j * m + j]);
			for (int i = 0; i < j; i++) c[i] = c[i] - y[j] * r[j * m + i];
		}

		// y = Z * [y1; 0]
		apply_z(r, m, rank, n, taus, heads, y);

		foreach (j, p : perm) sol.x[p] = y[j];
	};

	if (calculate_residual)
	{
		// Residual with the original matrix.
		for (int i = 0; i < m; i++)
		{
			Rhs acc = {};
			for (int j = 0; j < n; j++)
			{
				acc = acc + sol.x[j] * self.coeffs[(sz)(i * n + j)];
			}
			sol.residual[i] = acc - self.rhs[i];
		}
	}

	if (strict && sol.rank < n) return SINGULAR~;
	return sol;
}

<*
 The value of an unknown, or SINGULAR if the system does not fix it.

 @require col >= 0 && col < self.cols : "Column out of range"
*>
fn Rhs? ReducedLinearSystem.get(&self, int col)
{
	if (!self.is_determined(col)) return SINGULAR~;
	int r = self.pivot_row[col];
	return self.b[r] * (1.0 / self.a[r * self.cols + col]);
}

<*
 Is the value of this unknown fixed by the system? True if the column has a pivot
 and no free unknown takes part in its row.

 @require col >= 0 && col < self.cols : "Column out of range"
*>
fn bool ReducedLinearSystem.is_determined(&self, int col)
{
	int r = self.pivot_row[col];
	if (r < 0) return false;
	for (int c = 0; c < self.cols; c++)
	{
		if (c != col && math::abs(self.a[r * self.cols + c]) > self.tol) return false;
	}
	return true;
}


// In-place column-pivoted Householder QR on a column major matrix (element (i, j) is r[j * m + i]).
// Applies Q^T to c. Returns the rank.
// On return the upper triangle of the first `rank` columns holds R.
fn int factor_qr(double[] r, int m, int n, Rhs[] c, int[] perm, double[] v, double tol) <.LinearSystem> @local
{
	int steps = m < n ? m : n;
	double cutoff = tol;
	int rank = 0;

	for (int k = 0; k < steps; k++)
	{
		// Pivot: the remaining column with the largest norm (recomputed, no downdating drift).
		int best = k;
		double best_norm2 = -1;
		for (int j = k; j < n; j++)
		{
			double s = 0;
			for (int i = k; i < m; i++) s += r[j * m + i] * r[j * m + i];
			if (s > best_norm2)
			{
				best_norm2 = s;
				best = j;
			}
		}
		double norm = math::sqrt(best_norm2);

		if (k == 0 && cutoff < 0) cutoff = math::DOUBLE_EPSILON * (m > n ? m : n) * norm;
		if (norm <= cutoff || norm == 0) break;
		rank = k + 1;

		if (best != k)
		{
			for (int i = 0; i < m; i++) @swap(r[k * m + i], r[best * m + i]);
			@swap(perm[k], perm[best]);
		}

		// Householder vector for column k, rows k..m.
		double alpha = r[k * m + k] > 0 ? -norm : norm;
		double vnorm2 = 0;
		for (int i = k; i < m; i++)
		{
			v[i] = r[k * m + i];
			if (i == k) v[i] -= alpha;
			vnorm2 += v[i] * v[i];
		}
		if (vnorm2 > 0)
		{
			double scale = 2.0 / vnorm2;
			for (int j = k + 1; j < n; j++)
			{
				double s = 0;
				for (int i = k; i < m; i++) s += v[i] * r[j * m + i];
				s *= scale;
				for (int i = k; i < m; i++) r[j * m + i] -= s * v[i];
			}
			Rhs s = {};
			for (int i = k; i < m; i++) s = s + c[i] * v[i];
			s = s * scale;
			for (int i = k; i < m; i++) c[i] = c[i] - s * v[i];
		}
		r[k * m + k] = alpha;
		for (int i = k + 1; i < m; i++) r[k * m + i] = 0;
	}
	return rank;
}

// Householder reflectors from the right, zeroing R12 row by row (bottom to top).
// Reflector i acts on indices {i, rank..n}. Its tail is kept in row i of r (columns rank..n),
// its head in heads[i], and 2 / (v.v) in taus[i]. tmp needs room for `rank` entries.
fn void reduce_to_triangular(double[] r, int m, int n, int rank,
	double[] taus, double[] heads, double[] tmp) <.LinearSystem> @local
{
	if (rank == n) return;
	for (int i = rank - 1; i >= 0; i--)
	{
		double tail2 = 0;
		for (int j = rank; j < n; j++) tail2 += r[j * m + i] * r[j * m + i];
		double diag = r[i * m + i];
		if (tail2 == 0)
		{
			taus[i] = 0;
			heads[i] = 0;
			continue;
		}
		double norm = math::sqrt(diag * diag + tail2);
		double beta = diag > 0 ? -norm : norm;
		double head = diag - beta;
		double scale = 2.0 / (head * head + tail2);
		heads[i] = head;
		taus[i] = scale;

		// Apply to the rows above (they are already reduced against later reflectors),
		// column by column so that the inner loops run along memory.
		for (int row = 0; row < i; row++) tmp[row] = head * r[i * m + row];
		for (int j = rank; j < n; j++)
		{
			double t = r[j * m + i];
			for (int row = 0; row < i; row++) tmp[row] += t * r[j * m + row];
		}
		for (int row = 0; row < i; row++) tmp[row] *= scale;
		for (int row = 0; row < i; row++) r[i * m + row] -= tmp[row] * head;
		for (int j = rank; j < n; j++)
		{
			double t = r[j * m + i];
			for (int row = 0; row < i; row++) r[j * m + row] -= tmp[row] * t;
		}
		r[i * m + i] = beta;
		// The tail of row i is kept as the reflector (logically zero in T).
	}
}

// y = H_{rank-1} ... H_0 y, where only y[0..rank] is nonzero on entry.
fn void apply_z(double[] r, int m, int rank, int n, double[] taus,
	double[] heads, Rhs[] y) <.LinearSystem> @local
{
	for (int i = 0; i < rank; i++)
	{
		if (taus[i] == 0) continue;
		Rhs s = y[i] * heads[i];
		for (int j = rank; j < n; j++) s = s + y[j] * r[j * m + i];
		s = s * taus[i];
		y[i] = y[i] - s * heads[i];
		for (int j = rank; j < n; j++) y[j] = y[j] - s * r[j * m + i];
	}
}





<*
 Reduce the system to reduced row echelon form using Gauss-Jordan elimination with
 partial pivoting. Much cheaper than `solve` when the system is small or sparse,
 and it tells you which unknowns are fixed (see `ReducedLinearSystem.is_determined`).

 Unlike `solve` this does not detect inconsistent systems, and it does not give a
 best fit for unknowns that are not determined.

 Rhs only needs `Rhs - Rhs` and `Rhs * double`.

 @param allocator : "The allocator used for the reduced system"
 @param tol : "Pivots with magnitude <= tol count as zero. Negative: eps * max(rows, cols) * max |a|"
*>
fn ReducedLinearSystem{Rhs} LinearSystem.reduce(&self, Allocator allocator, double tol = -1)
{
	int m = (int)self.rhs.len();
	int n = self.cols;
	int len = m * n;
	ReducedLinearSystem{Rhs} red = {
		.rows = m,
		.cols = n,
		.mem = allocator,
		.a = alloc::alloc_array(allocator, double, len),
		.b = alloc::alloc_array(allocator, Rhs, m),
		.pivot_row = alloc::alloc_array(allocator, int, n)
	};
	// Work on copies, the caller's data is never modified. Everything is overwritten below.
	mem::copy(red.a, self.coeffs.entries, len * double::size, $dst_align: double::alignment, $src_align: double::alignment);
	mem::copy(red.b, self.rhs.entries, m * Rhs::size, $dst_align: Rhs::alignment, $src_align: Rhs::alignment);

	red.pivot_row[..] = -1;

	if (tol < 0)
	{
		double max_abs = 0;
		foreach (v : red.a) max_abs = math::max(max_abs, math::abs(v));
		tol = math::DOUBLE_EPSILON * (m > n ? m : n) * max_abs;
	}
	red.tol = tol;

	double* a = red.a;
	Rhs* b = red.b;
	int row = 0;
	for (int col = 0; col < n && row < m; col++)
	{
		// Partial pivoting: the largest entry in this column at or below `row`.
		int pivot = row;
		for (int r = row + 1; r < m; r++)
		{
			if (math::abs(a[r * n + col]) > math::abs(a[pivot * n + col])) pivot = r;
		}
		if (math::abs(a[pivot * n + col]) <= tol) continue;
		if (pivot != row)
		{
			for (int c = 0; c < n; c++) @swap(a[row * n + c], a[pivot * n + c]);
			@swap(b[row], b[pivot]);
		}

		// Eliminate the column from every other row, skipping rows that already have zero.
		double* prow = &a[row * n];
		double pivot_value = prow[col];
		for (int r = 0; r < m; r++)
		{
			if (r == row) continue;
			double* trow = &a[r * n];
			double factor = trow[col] / pivot_value;
			if (!factor) continue;
			for (int c = col + 1; c < n; c++) trow[c] -= factor * prow[c];
			trow[col] = 0;
			b[r] = b[r] - b[row] * factor;
		}
		red.pivot_row[col] = row;
		row++;
	}
	red.rank = row;
	return red;
}
