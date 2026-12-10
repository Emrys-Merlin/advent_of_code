pub fn gaussian_elimination(aa: &mut [Vec<f64>], tol: f64) {
    if aa.is_empty() {
        return;
    }

    let n_rows = aa.len();
    let n_cols = aa[0].len();
    let mut row_idx = 0_usize;
    let mut col_idx = 0_usize;

    while (row_idx < n_rows) && (col_idx < n_cols) {
        let pivot_idx = (row_idx..n_rows)
            .max_by(|&i, &j| aa[i][col_idx].abs().total_cmp(&aa[j][col_idx].abs()))
            .unwrap();

        if is_zero(aa[pivot_idx][col_idx], tol) {
            (row_idx..n_rows).for_each(|idx| aa[idx][col_idx] = 0.);
            col_idx += 1;
            continue;
        }

        aa.swap(pivot_idx, row_idx);
        ((row_idx + 1)..n_rows).for_each(|idx| {
            let f = aa[idx][col_idx] / aa[row_idx][col_idx];
            aa[idx][col_idx] = 0.;

            ((col_idx + 1)..n_cols).for_each(|idx2| aa[idx][idx2] -= f * aa[row_idx][idx2]);
        });
        row_idx += 1;
        col_idx += 1;
    }
}

pub fn is_zero(x: f64, tol: f64) -> bool {
    x.abs() < tol
}
