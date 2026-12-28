use sat::solver::*;

fn main() {
    let count = 100;
    for i in 1..count {
        let path = format!("data/uf20-91/uf20-0{i}.cnf");
        let instance = SatInstance::new_from_file(&path);
        let mut solver = NaiveDpSolver::new(instance.clone());

        let sat = solver.solve();
        if let Sat::Satisfiable(assigns) = sat {
            assert!(instance.verify(&assigns));
            println!("Test {i}/{count} passed!");
        }
    }
}
