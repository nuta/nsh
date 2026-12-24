//! `times`, and the `time` keyword: the CPU times of the shell and its
//! children.
use std::mem;
use std::ops;
use std::time::Instant;

use super::write_stdout;
use crate::ast::TimeFormat;
use crate::io;
use crate::shell::Shell;
use crate::shell::Unwind;

fn format_ticks(ticks: libc::clock_t, ticks_per_sec: i64) -> String {
    let secs = ticks as f64 / ticks_per_sec as f64;
    let minutes = (secs / 60.0) as i64;
    format!("{}m{:.3}s", minutes, secs - minutes as f64 * 60.0)
}

pub fn times(_shell: &mut Shell, _argv: &[Vec<u8>]) -> Result<i32, Unwind> {
    let mut tms = libc::tms {
        tms_utime: 0,
        tms_stime: 0,
        tms_cutime: 0,
        tms_cstime: 0,
    };

    unsafe {
        libc::times(&mut tms);
    }

    let hz = unsafe { libc::sysconf(libc::_SC_CLK_TCK) } as i64;
    let text = format!(
        "{} {}\n{} {}\n",
        format_ticks(tms.tms_utime, hz),
        format_ticks(tms.tms_stime, hz),
        format_ticks(tms.tms_cutime, hz),
        format_ticks(tms.tms_cstime, hz)
    );

    let _ = write_stdout(text.as_bytes());
    Ok(0)
}

/// Measures a pipeline for the `time` keyword.
pub struct Timer {
    start: Instant,
    cpu: CpuTime,
    /// `Shell::peak_child_memory` before the start, restored at the end so
    /// that an enclosing `time` sees the peak too.
    saved_peak_memory: u64,
}

impl Timer {
    pub fn start(shell: &mut Shell) -> Timer {
        let saved_peak_memory = shell.peak_child_memory;
        shell.peak_child_memory = 0;
        Timer {
            start: Instant::now(),
            cpu: CpuTime::read(),
            saved_peak_memory,
        }
    }

    /// Prints the times taken since the start to stderr.
    pub fn report(&self, shell: &mut Shell, format: TimeFormat) {
        let real = self.start.elapsed().as_secs_f64();
        let cpu = CpuTime::read() - self.cpu;
        let memory = shell.peak_child_memory;
        shell.peak_child_memory = memory.max(self.saved_peak_memory);

        let text = match format {
            TimeFormat::Posix => format!(
                "real {:.2}\nuser {:.2}\nsys {:.2}\n",
                real, cpu.user, cpu.sys
            ),
            TimeFormat::Default => format_line(real, cpu, memory),
        };

        io::write_all(2, text.as_bytes());
    }
}

/// Formats the times in one line like
/// `real 1.234s  user 0.812s  sys 0.103s  cpu 74%  mem 23.4M`.
fn format_line(real: f64, cpu: CpuTime, memory: u64) -> String {
    use std::fmt::Write;

    let mut line = format!(
        "real {:.3}s  user {:.3}s  sys {:.3}s",
        real, cpu.user, cpu.sys
    );

    // Under a millisecond, the percentage is just rounding noise.
    if real >= 0.001 {
        let percent = (cpu.user + cpu.sys) / real * 100.0;
        let _ = write!(line, "  cpu {:.0}%", percent);
    }

    // Commands run in the shell itself have no peak of their own.
    if memory > 0 {
        let _ = write!(line, "  mem {}", format_bytes(memory));
    }

    line.push('\n');
    line
}

/// Formats a size like `23.4M`.
fn format_bytes(bytes: u64) -> String {
    let mut value = bytes as f64 / 1024.0;
    let mut unit = 'K';
    for larger in ['M', 'G'] {
        if value < 1024.0 {
            break;
        }

        value /= 1024.0;
        unit = larger;
    }

    format!("{:.1}{}", value, unit)
}

/// The user and system CPU seconds of the shell and its waited-for
/// children.
#[derive(Clone, Copy, Default)]
struct CpuTime {
    user: f64,
    sys: f64,
}

impl ops::Sub for CpuTime {
    type Output = CpuTime;

    fn sub(self, other: CpuTime) -> CpuTime {
        CpuTime {
            user: self.user - other.user,
            sys: self.sys - other.sys,
        }
    }
}

impl CpuTime {
    fn read() -> CpuTime {
        let mut cpu = CpuTime::default();
        for who in [libc::RUSAGE_SELF, libc::RUSAGE_CHILDREN] {
            let mut usage: libc::rusage = unsafe { mem::zeroed() };
            unsafe {
                libc::getrusage(who, &mut usage);
            }

            cpu.user += seconds(usage.ru_utime);
            cpu.sys += seconds(usage.ru_stime);
        }

        cpu
    }
}

fn seconds(time: libc::timeval) -> f64 {
    time.tv_sec as f64 + time.tv_usec as f64 / 1e6
}
