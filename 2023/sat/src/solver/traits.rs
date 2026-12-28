use crate::SatInstance;

#[derive(Debug, PartialEq)]
pub enum Sat {
    Satisfiable(Vec<bool>),
    Unsatisfiable,
}

pub trait SatSolver {
    fn solve(&mut self) -> Sat;
}

#[derive(Clone, PartialEq, Debug)]
#[repr(u8)]
pub enum Assign {
    True = 1,
    False = 0,
    Unknown = 2,
}

use Assign::*;

pub trait DpSolver {
    fn new(instance: SatInstance) -> Self;
    fn init(&mut self);
    fn assigns(&self) -> Vec<Assign>;
    fn decide(&mut self) -> bool;
    fn bcp(&mut self) -> bool;
    fn resolve_conflict(&mut self) -> bool;
}

impl<T: DpSolver> SatSolver for T {
    fn solve(&mut self) -> Sat {
        self.init();
        loop {
            if !self.decide() {
                return Sat::Satisfiable(
                    self.assigns()
                        .iter()
                        .skip(1)
                        .map(|val| match val {
                            True => true,
                            False => false,
                            _ => unreachable!(),
                        })
                        .collect(),
                );
            }
            while !self.bcp() {
                if !self.resolve_conflict() {
                    return Sat::Unsatisfiable;
                }
            }
        }
    }
}

impl std::fmt::Display for Sat {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Sat::Unsatisfiable => write!(f, "Unsat")?,
            Sat::Satisfiable(assigns) => {
                write!(f, "Sat, Assigns:")?;
                for (i, val) in assigns.iter().skip(1).enumerate() {
                    write!(f, " {}{}", if *val { "" } else { "-" }, i + 1)?;
                }
            }
        }
        Ok(())
    }
}
