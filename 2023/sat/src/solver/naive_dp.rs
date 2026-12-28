
pub use super::traits::{Assign::*, *};
use crate::utils::SatInstance;

type Clause = Vec<i32>;

pub struct NaiveDpSolver {
    clauses: Vec<Clause>,
    decision_stack: Vec<Decision>,
    assigns: Vec<Assign>,
}

type Implication = (u32, bool);

#[derive(Clone, Default, Debug)]
pub struct Decision {
    tried_both: bool,
    var: usize,
    assign: bool,
    implications: Vec<Implication>,
}

impl Decision {
    fn new(var: usize, val: bool) -> Self {
        Decision {
            var,
            assign: val,
            tried_both: false,
            implications: vec![],
        }
    }
}

impl DpSolver for NaiveDpSolver {
    fn init(&mut self) {}
    fn new(instance: SatInstance) -> Self {
        let assigns = vec![Unknown; instance.size.0 as usize + 1];
        let decision_stack = vec![];
        NaiveDpSolver {
            clauses: instance
                .clauses
                .iter()
                .map(|x| x.iter().map(|lit| lit.into_value().get()).collect())
                .collect(),
            decision_stack,
            assigns,
        }
    }

    fn assigns(&self) -> Vec<Assign> {
        self.assigns.clone()
    }

    fn decide(&mut self) -> bool {
        // Select a variable that is not curently assigned, and give it a value
        if let Some((var, _)) = self
            .assigns
            .iter()
            .enumerate()
            .find(|(_, val)| val == &&Unknown)
        {
            let d = Decision::new(var, true);
            self.assigns[var] = True;
            self.decision_stack.push(d);
            true
        } else {
            false
        }
    }

    fn bcp(&mut self) -> bool {
        let implications = &mut self.decision_stack.last_mut().unwrap().implications;
        let mut i = 0;
        while i < self.clauses.len() {
            let clause = &self.clauses[i];
            let mut unknown = 0;
            let mut unknown_sign = false;
            let mut unknown_cnt = 0;
            let mut val = false;
            for lit in clause {
                let var = lit.unsigned_abs() as usize;
                match self.assigns[var] {
                    False => val |= !lit.is_positive(),
                    True => val |= lit.is_positive(),
                    Unknown => {
                        if unknown_cnt > 1 {
                            continue;
                        }
                        unknown = var as u32;
                        unknown_sign = lit.is_positive();
                        unknown_cnt += 1;
                    }
                };
            }
            if !val {
                if unknown_cnt == 1 {
                    self.assigns[unknown as usize] = if unknown_sign { True } else { False };
                    implications.push((unknown, unknown_sign));
                    i = 0;
                    continue;
                } else if unknown_cnt == 0 {
                    return false;
                }
            }
            i += 1;
        }
        true
    }

    fn resolve_conflict(&mut self) -> bool {
        while let Some(d) = &mut self.decision_stack.last_mut() {
            // Invalidate the old implications for the global assigns
            d.implications
                .iter()
                .for_each(|(var, _)| self.assigns[(*var) as usize] = Unknown);
            if d.tried_both {
                // Remove the decision
                self.assigns[d.var] = Unknown;
                self.decision_stack.pop();
                // Try next decision
                continue;
            } else {
                // Flip the assignment and find new implications
                d.assign = !d.assign;
                self.assigns[d.var] = if d.assign { True } else { False };
                d.tried_both = true;
                d.implications.drain(..);
                return true;
            }
        }
        false
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_naive_dp_solver() {
        // Sat
        let count = 200;
        for i in 1..=count {
            let path = format!("data/uf20-91/uf20-0{i}.cnf");
            let instance = SatInstance::new_from_file(&path);
            let mut solver = NaiveDpSolver::new(instance.clone());

            let sat = solver.solve();
            println!("Result #{i}: {sat}");
            if let Sat::Satisfiable(assigns) = sat {
                assert!(instance.verify(&assigns));
            } else {
                assert!(false);
            }
        }
    }

    #[test]
    fn test_naive_dp_solver_unsat() {
        // Unsat
        let count = 200;
        for i in 1..=count {
            let path = format!("data/uuf50-218/uuf50-0{i}.cnf");
            let instance = SatInstance::new_from_file(&path);
            let mut solver = NaiveDpSolver::new(instance.clone());

            let sat = solver.solve();
            println!("Result #{i}: {sat}");
            assert_eq!(sat, Sat::Unsatisfiable);
        }
    }
}
