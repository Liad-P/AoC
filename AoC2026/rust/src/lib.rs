use std::{fmt::Debug, time::Instant};

/// Runs `f`, printing its result and how long it took.
pub fn timed<T: Debug>(name: &str, f: impl FnOnce() -> T) -> T {
    let start = Instant::now();
    let result = f();
    println!("{name}: {result:?} ({:?})", start.elapsed());
    result
}
