mod elimination;
use std::iter::zip;

use pyo3::{exceptions::PyValueError, prelude::*};

use crate::linear_algebra::elimination::{gaussian_elimination, is_zero};

#[pyfunction]
#[pyo3(signature = (aa, b, with_basis = true, tol = 1e-9))]
pub fn solve(
    aa: Vec<Vec<f64>>,
    b: Vec<f64>,
    with_basis: bool,
    tol: f64,
) -> PyResult<(bool, Vec<f64>, Vec<Vec<f64>>)> {
    let n_cols = aa.first().map_or(0, Vec::len);
    if n_cols == 0 {
        return Err(PyValueError::new_err("Cannot handle an empty system."));
    }
    if aa.len() != b.len() {
        return Err(PyValueError::new_err(format!(
            "aa has {} rows but b has {} entries",
            aa.len(),
            b.len()
        )));
    }
    if let Some(i) = aa.iter().position(|row| row.len() != n_cols) {
        return Err(PyValueError::new_err(format!(
            "row {i} has {} entries, expected {n_cols}",
            aa[i].len()
        )));
    }
    let mut ab = zip(aa, b)
        .map(|(mut lhs, rhs)| {
            lhs.push(rhs);
            lhs
        })
        .collect::<Vec<Vec<f64>>>();

    gaussian_elimination(&mut ab, tol);
    let pivots = get_pivots(&ab, tol);
    if let Some(&(_, j)) = pivots.last()
        && j == n_cols
    {
        return Ok((false, vec![], vec![]));
    }

    let particular = backfill(&ab, &pivots, None);
    let mut basis = vec![];
    if with_basis {
        let mut dep_variables = vec![false; n_cols];
        pivots.iter().for_each(|(_, j)| dep_variables[*j] = true);
        basis = (0..n_cols)
            .filter_map(|i| {
                if dep_variables[i] {
                    None
                } else {
                    Some(backfill(&ab, &pivots, Some(i)))
                }
            })
            .collect()
    }

    Ok((true, particular, basis))
}

pub fn register(m: &Bound<'_, PyModule>) -> PyResult<()> {
    m.add_function(wrap_pyfunction!(solve, m)?)?;
    Ok(())
}

fn backfill(ab: &[Vec<f64>], pivots: &[(usize, usize)], free_variable: Option<usize>) -> Vec<f64> {
    let mut res = vec![0.; ab[0].len() - 1];
    let (sign, fv) = match free_variable {
        None => (1., ab[0].len() - 1),
        Some(x) => {
            res[x] = 1.;
            (-1., x)
        }
    };

    pivots.iter().rev().enumerate().for_each(|(idx, (i, j))| {
        let mut pi = sign * ab[*i][fv];
        pivots.iter().rev().take(idx).for_each(|(_, other_j)| {
            pi -= ab[*i][*other_j] * res[*other_j];
        });
        res[*j] = pi / ab[*i][*j]
    });

    res
}

fn get_pivots(aa: &[Vec<f64>], tol: f64) -> Vec<(usize, usize)> {
    aa.iter()
        .enumerate()
        .filter_map(|(i, row)| row.iter().position(|&a| !is_zero(a, tol)).map(|j| (i, j)))
        .collect()
}
