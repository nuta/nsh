//! `times`: prints the CPU times of the shell and its children.
use super::write_stdout;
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
