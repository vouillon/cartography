//! CCH build side (native, uses `std` freely): nested-dissection order by
//! inertial flow, contraction into a [`cch::Cch`] topology, the Dijkstra
//! oracle, random test graphs and statistics; the routing runtime through its
//! export table ([`runtime`]), its oracles ([`oracle`]) and synthetic routing
//! packs ([`synth`]). The runtime half
//! (customisation, query, unpacking, file readers) lives in the `cch`
//! crate and is re-exported here.

pub mod cells;
pub mod contract;
pub mod cutter;
pub mod dijkstra;
pub mod fetchsim;
pub mod flatio;
pub mod flow;
pub mod generate;
pub mod group;
pub mod oracle;
pub mod order;
pub mod parallel;
pub mod reduce;
pub mod rng;
pub mod runtime;
pub mod stats;
pub mod synth;
pub mod undirected;

pub use cch;
pub use contract::contract;
pub use order::{Cutter, NestedDissection, OrderConfig, nested_dissection};
pub use undirected::SymGraph;

use cch::{Cch, Graph};
use std::time::{Duration, Instant};

/// Wall-clock times of a build.
#[derive(Clone, Copy, Debug, Default)]
pub struct BuildTimes {
    /// Symmetrisation of the input graph.
    pub symmetrize: Duration,
    /// Nested-dissection order.
    pub order: Duration,
    /// Contraction.
    pub contract: Duration,
}

/// Orders and contracts `graph`: the whole metric-independent build.
pub fn build(graph: &Graph, cfg: &OrderConfig) -> (Cch<'static>, BuildTimes) {
    let t0 = Instant::now();
    let sym = SymGraph::from_graph(graph);
    crate::memtrace("sym");
    let t1 = Instant::now();
    let nd = nested_dissection(&sym, &graph.lon, &graph.lat, cfg);
    crate::memtrace("order");
    // The ordering's temporary parts and cutters are freed by now, in pieces
    // scattered over the heap: give the pages back before the contraction
    // allocates its own arrays.
    trim();
    crate::memtrace("order trimmed");
    let t2 = Instant::now();
    let cch = contract(graph, &sym, &nd);
    crate::memtrace("contract");
    let t3 = Instant::now();
    (
        cch,
        BuildTimes {
            symmetrize: t1 - t0,
            order: t2 - t1,
            contract: t3 - t2,
        },
    )
}

/// Returns the free memory of the allocator to the system (glibc's
/// `malloc_trim`, which also releases free pages in the middle of the heap).
pub fn trim() {
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    {
        unsafe extern "C" {
            fn malloc_trim(pad: usize) -> i32;
        }
        unsafe {
            malloc_trim(0);
        }
    }
}

/// Makes every thread allocate from the one main heap (glibc's
/// `M_ARENA_MAX` = 1). With an arena per thread, the memory freed by the
/// parallel ordering stays in the threads' arenas, out of reach of the
/// contraction that follows on the main thread: the peak of a build (IdF,
/// `--open bicycle,foot`) goes from 0.75 GB to 0.5 GB with one arena, and
/// the ordering is not slower (its threads allocate little once started).
pub fn single_arena() {
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    {
        const M_ARENA_MAX: i32 = -8;
        unsafe extern "C" {
            fn mallopt(param: i32, value: i32) -> i32;
        }
        unsafe {
            mallopt(M_ARENA_MAX, 1);
        }
    }
}

/// A file mapped in memory, read-only. Its pages are the system's file
/// cache, not the process's own memory: a pack or a graph of a country is
/// several gigabytes, which [`std::fs::read`] would copy.
pub struct Mapped {
    ptr: *const u8,
    len: usize,
}

// The mapping is read-only and lives as long as the value.
unsafe impl Send for Mapped {}
unsafe impl Sync for Mapped {}

#[cfg(unix)]
mod sys {
    use std::ffi::c_void;
    pub const PROT_READ: i32 = 1;
    pub const MAP_PRIVATE: i32 = 2;
    unsafe extern "C" {
        pub fn mmap(
            addr: *mut c_void,
            len: usize,
            prot: i32,
            flags: i32,
            fd: i32,
            off: i64,
        ) -> *mut c_void;
        pub fn munmap(addr: *mut c_void, len: usize) -> i32;
    }
}

impl Mapped {
    /// Maps the file at `path` (an empty file gives an empty slice).
    #[cfg(unix)]
    pub fn open(path: &str) -> std::io::Result<Mapped> {
        use std::os::fd::AsRawFd;
        let f = std::fs::File::open(path)?;
        let len = f.metadata()?.len() as usize;
        if len == 0 {
            return Ok(Mapped {
                ptr: std::ptr::NonNull::<u8>::dangling().as_ptr(),
                len: 0,
            });
        }
        let p = unsafe {
            sys::mmap(
                std::ptr::null_mut(),
                len,
                sys::PROT_READ,
                sys::MAP_PRIVATE,
                f.as_raw_fd(),
                0,
            )
        };
        if p as isize == -1 {
            return Err(std::io::Error::last_os_error());
        }
        Ok(Mapped {
            ptr: p as *const u8,
            len,
        })
    }
}

impl std::ops::Deref for Mapped {
    type Target = [u8];
    fn deref(&self) -> &[u8] {
        unsafe { std::slice::from_raw_parts(self.ptr, self.len) }
    }
}

impl Drop for Mapped {
    fn drop(&mut self) {
        #[cfg(unix)]
        if self.len > 0 {
            unsafe {
                sys::munmap(self.ptr as *mut std::ffi::c_void, self.len);
            }
        }
    }
}

/// With `CCH_MEMTRACE` set in the environment, prints the process's memory
/// (resident, peak, anonymous) after a stage of `cch build` or `cch cells`:
/// to see which stage sets the peak of a build at the scale of a country.
pub fn memtrace(stage: &str) {
    if std::env::var_os("CCH_MEMTRACE").is_none() {
        return;
    }
    let s = std::fs::read_to_string("/proc/self/status").unwrap_or_default();
    let f = |k: &str| {
        s.lines()
            .find(|l| l.starts_with(k))
            .and_then(|l| l.split_whitespace().nth(1))
            .and_then(|x| x.parse::<u64>().ok())
            .unwrap_or(0)
            / 1024
    };
    eprintln!(
        "[mem] {stage:<28} rss {:>6} MB  hwm {:>6} MB  anon {:>6} MB",
        f("VmRSS:"),
        f("VmHWM:"),
        f("RssAnon:")
    );
}
