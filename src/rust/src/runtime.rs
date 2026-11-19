//! Process-global tokio runtime. Every exported function blocks on it.
//!
//! It is created on first use and can be shut down (`shutdown()`, called from
//! an R exit finalizer and from `.onUnload()`), so its threads stop before
//! process teardown. Use after shutdown starts a new runtime. (The Windows
//! crash on exit after TLS use was aws-lc, not the runtime: see
//! src/Makevars.win.in.)
//!
//! A forked child (`parallel::mclapply()`, `mcparallel()`) inherits the
//! parent's runtime without its worker threads, and blocking on it would hang
//! forever. So the runtime records the process that made it, and use from any
//! other process is an error instead.

use std::sync::atomic::{AtomicU32, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;
use tokio::runtime::Runtime;

static RT: Mutex<Option<Arc<Runtime>>> = Mutex::new(None);
/// The process that made the runtime in RT (0: none).
static RT_PID: AtomicU32 = AtomicU32::new(0);

fn forked() -> bool {
    let pid = RT_PID.load(Ordering::SeqCst);
    pid != 0 && pid != std::process::id()
}

/// Worker threads: `ICECHUNK_R_THREADS` if set (> 0); else 2 under
/// `R CMD check --as-cran`, which sets `_R_CHECK_LIMIT_CORES_` (CRAN policy:
/// at most two cores); else 4.
fn worker_threads() -> usize {
    if let Some(n) = std::env::var("ICECHUNK_R_THREADS")
        .ok()
        .and_then(|s| s.trim().parse::<usize>().ok())
        .filter(|&n| n > 0)
    {
        return n;
    }
    let limited = std::env::var("_R_CHECK_LIMIT_CORES_")
        .map(|v| !matches!(v.trim().to_ascii_lowercase().as_str(), "" | "false" | "no" | "0"))
        .unwrap_or(false);
    if limited { 2 } else { 4 }
}

fn build() -> Runtime {
    let threads = worker_threads();
    tokio::runtime::Builder::new_multi_thread()
        .worker_threads(threads)
        .enable_all()
        .build()
        .expect("icechunk: failed to create tokio runtime")
}

pub(crate) fn rt() -> Arc<Runtime> {
    if forked() {
        // extendr turns a panic with a message into an R error with it, and
        // R/errors.R into a condition of class icechunk_fork
        crate::err::quiet_hook();
        panic!(
            "[icechunk:fork] tabularberg can't be used in a forked process (parallel::mclapply(), \
             mcparallel()) once the parent process has used it: the parent's runtime threads \
             don't exist here. Use a socket cluster (parallel::makeCluster(), \
             future::multisession) or callr instead."
        );
    }
    let mut g = RT.lock().unwrap_or_else(|e| e.into_inner());
    g.get_or_insert_with(|| {
        RT_PID.store(std::process::id(), Ordering::SeqCst);
        Arc::new(build())
    })
    .clone()
}

pub(crate) fn block_on<F: std::future::Future>(f: F) -> F::Output {
    rt().block_on(f)
}

/// Stop the worker threads and drop every task (connection pools included).
/// Returns false if there was no runtime, or it is in use elsewhere (then it
/// is left alone).
pub(crate) fn shutdown() -> bool {
    if forked() {
        // the parent's runtime: its threads aren't here to stop or join
        return false;
    }
    let taken = RT.lock().unwrap_or_else(|e| e.into_inner()).take();
    match taken.map(Arc::try_unwrap) {
        Some(Ok(rt)) => {
            rt.shutdown_timeout(Duration::from_secs(2));
            RT_PID.store(0, Ordering::SeqCst);
            true
        }
        Some(Err(shared)) => {
            *RT.lock().unwrap_or_else(|e| e.into_inner()) = Some(shared);
            false
        }
        None => false,
    }
}
