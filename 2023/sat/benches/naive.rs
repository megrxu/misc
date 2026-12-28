use std::time::Duration;

use criterion::{
    criterion_group, criterion_main, measurement::WallTime, BenchmarkGroup, Criterion,
};
use sat::solver::*;

fn criterion_solvers(group: &mut BenchmarkGroup<WallTime>) {
    let instance = SatInstance::new_from_file("data/uuf100-430/uuf100-01.cnf");
    group.bench_function("NaiveDpSolver", |b| {
        b.iter(|| {
            // solving the sat instances will output the solution as well, so we only test
            // unsat instances
            let mut solver = NaiveDpSolver::new(instance.clone());
            let _ = solver.solve();
        })
    });
}

fn criterion_benchmark(c: &mut Criterion) {
    let mut group = c.benchmark_group("uf100");

    group.measurement_time(Duration::new(10, 10));

    criterion_solvers(&mut group);

    group.finish();
}

mod perf;

criterion_group! {
    name = benches;
    config = Criterion::default().with_profiler(perf::FlamegraphProfiler::new(100));
    targets = criterion_benchmark
}
criterion_main!(benches);
