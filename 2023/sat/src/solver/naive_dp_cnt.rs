use cnf_parser::Literal;

pub use super::traits::{Assign::*, *};
use crate::utils::SatInstance;
use std::{collections::HashMap, vec};

#[derive(Clone, Default, Debug, PartialEq)]
struct NonZeroPair {
    fst: Option<i32>,
    snd: Option<i32>,
}

type Implication = i32;
type PairClause<'a> = (&'a Vec<Literal>, NonZeroPair);
type Clause = (Vec<i32>, NonZeroPair);

pub struct NaiveDpNonZeroSolver {
    instance: SatInstance,
    clauses: Vec<Clause>,
    decision_stack: Vec<NaiveDecision>,
    lit_clause_map: HashMap<i32, Vec<usize>>,
    non_zeros: Vec<NonZeroPair>,
    assigns: Vec<Assign>,
}

#[derive(Clone, Default, Debug)]
pub struct NaiveDecision {
    tried_both: bool,
    lit: i32,
    implications: Vec<Implication>,
}

impl NaiveDecision {
    fn new(lit: i32) -> Self {
        NaiveDecision {
            lit,
            tried_both: false,
            implications: vec![],
        }
    }
}

impl NonZeroPair {
    fn remove(&mut self, lit: i32) -> bool {
        match (self.fst, self.snd) {
            (Some(a), Some(b)) => a == lit || b == lit,
            (Some(a), None) => {
                if a == lit {
                    self.fst = None
                }
                false
            }
            _ => false,
        }
    }

    fn add(&mut self, lit: i32) {
        match (self.fst, self.snd) {
            (None, None) => {
                self.fst = Some(lit);
            }
            (Some(a), None) => {
                if a != lit {
                    self.snd = Some(lit);
                }
            }
            _ => {}
        }
    }
}

impl NaiveDpNonZeroSolver {
    fn new_non_zeros(&self, pair_clause: &PairClause<'_>) -> NonZeroPair {
        let mut non_zeros = pair_clause
            .0
            .iter()
            .filter(
                |x| match self.assigns[x.into_value().get().unsigned_abs() as usize] {
                    True => x.is_positive(),
                    False => !x.is_positive(),
                    Unknown => true,
                },
            )
            .map(|x| x.into_value().get())
            .take(2);
        NonZeroPair {
            fst: non_zeros.next(),
            snd: non_zeros.next(),
        }
    }

    fn find_non_zeros(&self, clause_idx: usize) -> NonZeroPair {
        let mut non_zeros = self.instance.clauses[clause_idx]
            .iter()
            .filter(
                |x| match self.assigns[x.into_value().get().unsigned_abs() as usize] {
                    True => x.is_positive(),
                    False => !x.is_positive(),
                    Unknown => true,
                },
            )
            .map(|x| x.into_value().get())
            .take(2);
        NonZeroPair {
            fst: non_zeros.next(),
            snd: non_zeros.next(),
        }
    }

    fn update_non_zeros(&mut self) {
        // Update all the nonzeros
        for clause_idx in 0..self.instance.clauses.len() {
            self.non_zeros[clause_idx] = self.find_non_zeros(clause_idx);
        }
    }

    fn remove_from_non_zeros(&mut self, lit: i32) {
        for &clause_idx in &self.lit_clause_map[&lit] {
            let pair = &mut self.non_zeros[clause_idx];
            if pair.remove(lit) {
                self.non_zeros[clause_idx] = self.find_non_zeros(clause_idx);
            }
        }
    }

    fn add_to_non_zeros(&mut self, lit: i32) {
        self.lit_clause_map[&lit]
            .iter()
            .for_each(|&clause_idx| self.non_zeros[clause_idx].add(lit))
    }

    fn clauses(&self, lit: i32) -> impl Iterator<Item = &'_ Vec<Literal>> {
        self.lit_clause_map[&lit]
            .iter()
            .map(|&idx| &self.instance.clauses[idx])
    }
}

impl DpSolver for NaiveDpNonZeroSolver {
    fn init(&mut self) {
        self.update_non_zeros();
    }
    fn new(instance: SatInstance) -> Self {
        let assigns = vec![Unknown; instance.size.0 as usize + 1];
        let non_zeros = vec![
            NonZeroPair {
                fst: None,
                snd: None
            };
            instance.size.1 as usize
        ];
        let decision_stack = Vec::new();

        let mut lit_clause_map = HashMap::new();
        for i in 1..=instance.size.0 {
            lit_clause_map.insert(i as i32, vec![]);
            lit_clause_map.insert(-(i as i32), vec![]);
        }
        for (i, clause) in instance.clauses.iter().enumerate() {
            for lit in clause {
                (*lit_clause_map.get_mut(&lit.into_value().get()).unwrap()).push(i)
            }
        }
        NaiveDpNonZeroSolver {
            clauses: instance
                .clauses
                .iter()
                .map(|clause| {
                    (
                        clause.iter().map(|lit| lit.into_value().get()).collect(),
                        NonZeroPair::default(),
                    )
                })
                .collect(),
            instance,
            non_zeros,
            lit_clause_map,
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
            .skip(1)
            .find(|(_, val)| val == &&Unknown)
        {
            self.assigns[var] = True;
            let lit = var as i32;
            let d = NaiveDecision::new(lit);
            self.decision_stack.push(d);
            self.remove_from_non_zeros(-lit);
            true
        } else {
            false
        }
    }

    fn bcp(&mut self) -> bool {
        let mut clause_idx = 0;
        while clause_idx < self.non_zeros.len() {
            match (
                self.non_zeros[clause_idx].fst,
                self.non_zeros[clause_idx].snd,
            ) {
                (None, _) => {
                    return false;
                }
                (Some(lit), None) => {
                    if self.assigns[lit.unsigned_abs() as usize] == Unknown {
                        self.decision_stack
                            .last_mut()
                            .unwrap()
                            .implications
                            .push(lit);
                        self.assigns[lit.unsigned_abs() as usize] =
                            if lit.is_positive() { True } else { False };
                        self.remove_from_non_zeros(-lit);
                        clause_idx = 0;
                    } else {
                        clause_idx += 1;
                    }
                }
                _ => {
                    clause_idx += 1;
                    continue;
                }
            }
        }
        true
    }

    fn resolve_conflict(&mut self) -> bool {
        while let Some(d) = &mut self.decision_stack.last_mut() {
            // Invalidate the old implications for the global assigns
            d.implications.iter().for_each(|lit| {
                let lit = *lit;
                self.assigns[(lit.unsigned_abs() as usize)] = Unknown;
                self.lit_clause_map[&lit].iter().for_each(|&clause_idx| {
                    self.non_zeros[clause_idx].add(lit);
                });
                self.lit_clause_map[&-lit].iter().for_each(|&clause_idx| {
                    self.non_zeros[clause_idx].add(-lit);
                });
            });

            let lit = d.lit;

            if d.tried_both {
                // Remove the decision
                self.assigns[d.lit.unsigned_abs() as usize] = Unknown;
                self.decision_stack.pop();
                self.add_to_non_zeros(lit);
                self.add_to_non_zeros(-lit);
                // try next decision
                continue;
            } else {
                // flip the assignment and find new implications
                d.lit = -d.lit;
                self.assigns[d.lit.unsigned_abs() as usize] =
                    if d.lit.is_positive() { True } else { False };
                d.tried_both = true;
                d.implications.drain(..);

                self.add_to_non_zeros(-lit);
                self.remove_from_non_zeros(lit);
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
    fn test_naive_dp_cnt_solver() {
        // Sat
        let count = 200;
        for i in 1..=count {
            let path = format!("data/uf20-91/uf20-0{i}.cnf");
            let instance = SatInstance::new_from_file(&path);
            let mut solver = NaiveDpNonZeroSolver::new(instance.clone());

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
            let mut solver = NaiveDpNonZeroSolver::new(instance.clone());

            let sat = solver.solve();
            println!("Result #{i}: {sat}");
            assert_eq!(sat, Sat::Unsatisfiable);
        }
    }
}
