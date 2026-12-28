use cnf_parser::parse_cnf;
use cnf_parser::{IoReader, Literal, Output};
use std::fs::File;

#[derive(Default, Clone)]
pub struct SatInstance {
    pub size: (u32, u32),
    pub head_clause: Vec<Literal>,
    pub clauses: Vec<Vec<Literal>>,
}

impl Output for SatInstance {
    type Error = &'static str;

    fn problem(&mut self, _num_variables: u32, _num_clauses: u32) -> Result<(), Self::Error> {
        self.size = (_num_variables, _num_clauses);
        Ok(())
    }

    fn literal(&mut self, literal: Literal) -> Result<(), Self::Error> {
        self.head_clause.push(literal);
        Ok(())
    }

    fn finalize_clause(&mut self) -> Result<(), Self::Error> {
        if self.head_clause.is_empty() {
            return Err("encountered empty clause");
        }
        self.clauses.push(std::mem::take(&mut self.head_clause));
        Ok(())
    }

    fn finish(&mut self) -> Result<(), Self::Error> {
        if !self.head_clause.is_empty() {
            self.finalize_clause()?
        }
        Ok(())
    }
}

impl SatInstance {
    pub fn new_from_file(file: &str) -> Self {
        let cnf_file = File::open(file).unwrap();
        let mut reader = IoReader(cnf_file);

        let mut instance = SatInstance::default();
        let _ = parse_cnf(&mut reader, &mut instance);
        instance
    }

    pub fn verify(&self, assignment: &[bool]) -> bool {
        for clause in &self.clauses {
            let mut satisfied = false;
            for literal in clause {
                let var = literal.variable().get() as usize;
                let val = assignment[var - 1];
                satisfied |= if literal.is_positive() { val } else { !val };
            }
            if !satisfied {
                return false;
            }
        }
        true
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_cnf_parser() {
        let instance = SatInstance::new_from_file("data/uf20-91/uf20-01.cnf");
        assert_eq!(instance.size, (20, 91));
    }
}
