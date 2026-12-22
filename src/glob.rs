//! Pathname expansion: matches a pattern like `src/*.rs` against files.
use std::ffi::OsStr;
use std::fs;
use std::os::unix::ffi::OsStrExt;
use std::os::unix::ffi::OsStringExt;

use crate::pattern;

/// Returns sorted paths matching the pattern, or nothing if none match.
pub fn glob(pattern: &[u8]) -> Vec<Vec<u8>> {
    // Paths found so far, each ending with `/` (or empty for the current
    // directory).
    let mut paths: Vec<Vec<u8>> = Vec::new();
    let mut components = crate::io::split(pattern, b'/');

    // An absolute path starts from the root.
    if pattern.first() == Some(&b'/') {
        paths.push(b"/".to_vec());
        components.remove(0);
    } else {
        paths.push(Vec::new());
    }

    let count = components.len();
    for (index, component) in components.into_iter().enumerate() {
        let last = index + 1 == count;
        let mut next = Vec::new();

        // Consecutive slashes or a trailing slash.
        if component.is_empty() {
            if last {
                for path in paths {
                    if is_dir(&path) {
                        next.push(path);
                    }
                }

                paths = next;
            } else {
                // Keep the extra slash in expanded pathnames.
                for path in &mut paths {
                    path.push(b'/');
                }
            }

            continue;
        }

        // A leading dot must be matched explicitly (also by a quoted `\.`).
        let explicit_dot = component[0] == b'.' || component.starts_with(b"\\.");
        for path in &paths {
            if pattern::has_meta(component) {
                for name in read_dir_sorted(path) {
                    // `*` does not match a leading dot.
                    if name[0] == b'.' && !explicit_dot {
                        continue;
                    }

                    if pattern::matches(component, &name) {
                        next.push(join(path, &name, last));
                    }
                }
            } else {
                let name = pattern::unescape(component);
                let joined = join(path, &name, last);
                if exists(&joined) {
                    next.push(joined);
                }
            }
        }

        paths = next;
        if paths.is_empty() {
            break;
        }
    }

    paths.sort();
    paths
}

fn join(dir: &[u8], name: &[u8], last: bool) -> Vec<u8> {
    let mut path = dir.to_vec();
    path.extend_from_slice(name);
    if !last {
        path.push(b'/');
    }

    path
}

fn read_dir_sorted(dir: &[u8]) -> Vec<Vec<u8>> {
    let dir_path = if dir.is_empty() { b"." as &[u8] } else { dir };
    let Ok(entries) = fs::read_dir(OsStr::from_bytes(dir_path)) else {
        return Vec::new();
    };

    let mut names = Vec::new();
    for entry in entries {
        let Ok(entry) = entry else {
            continue;
        };

        names.push(entry.file_name().into_vec());
    }

    names.sort();
    names
}

fn exists(path: &[u8]) -> bool {
    fs::symlink_metadata(OsStr::from_bytes(path)).is_ok()
}

fn is_dir(path: &[u8]) -> bool {
    match fs::metadata(OsStr::from_bytes(path)) {
        Ok(meta) => meta.is_dir(),
        Err(_) => false,
    }
}
