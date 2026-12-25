//! The layout of the file list, which looks like `git diff --stat`.
use crate::file::File;
use crate::paint::text_width;

/// The bar gets at least this width, if the paths are long.
const MIN_BAR_WIDTH: usize = 10;
const MAX_BAR_WIDTH: usize = 40;

/// The checkbox, ` | `, and the spaces around columns.
const FIXED_WIDTH: usize = 8;

/// `  new file`
const STATUS_WIDTH: usize = 10;

pub struct Stat {
    pub path_width: usize,
    pub count_width: usize,
    bar_width: usize,
    /// The number of changed lines in the most changed file.
    most_lines: usize,
}

impl Stat {
    pub fn new(files: &[File], columns: usize) -> Stat {
        let mut longest_path = 0;
        let mut most_lines = 0;
        for file in files {
            let (inserted, deleted) = file.count_lines();
            longest_path = longest_path.max(text_width(&file.path));
            most_lines = most_lines.max(inserted + deleted);
        }

        // Share the rest of the width between the paths and the bars.
        let count_width = most_lines.to_string().len();
        let rest = columns.saturating_sub(FIXED_WIDTH + count_width + STATUS_WIDTH);
        let path_width = longest_path.min(rest.saturating_sub(MIN_BAR_WIDTH));
        Stat {
            path_width,
            count_width,
            bar_width: (rest - path_width).min(MAX_BAR_WIDTH),
            most_lines,
        }
    }

    /// Returns how many `+` and `-` to show. It is a character per line if the
    /// most changed file fits in the width.
    ///
    /// Otherwise the length is the square root of the volume. A huge file (e.g.
    /// a lock file) would make all others look the same in a linear scale.
    pub fn bar(&self, inserted: usize, deleted: usize) -> (usize, usize) {
        if self.most_lines <= self.bar_width {
            return (inserted, deleted);
        }

        let total = inserted + deleted;
        let square = total * self.bar_width * self.bar_width / self.most_lines;
        let len = square.isqrt().max(total.min(1));
        if inserted == 0 || deleted == 0 {
            return if inserted > 0 { (len, 0) } else { (0, len) };
        }

        // Show at least one for each.
        let len = len.max(2);
        let inserted_len = (len * inserted / total).clamp(1, len - 1);
        (inserted_len, len - inserted_len)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn scales_bars() {
        let mut stat = Stat {
            path_width: 10,
            count_width: 3,
            bar_width: 20,
            most_lines: 20,
        };
        assert_eq!(stat.bar(7, 4), (7, 4));

        stat.most_lines = 200;
        assert_eq!(stat.bar(200, 0), (20, 0));
        assert_eq!(stat.bar(100, 100), (10, 10));
        assert_eq!(stat.bar(50, 0), (10, 0));
        assert_eq!(stat.bar(0, 1), (0, 1));
        assert_eq!(stat.bar(1, 1), (1, 1));
        assert_eq!(stat.bar(199, 1), (19, 1));
        assert_eq!(stat.bar(0, 0), (0, 0));
    }
}
