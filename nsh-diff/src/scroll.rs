//! Smooth scrolling.
//!
//! Input only changes `target`, and a single animation chases it. It moves
//! like a critically damped spring: it speeds up and slows down smoothly,
//! keeps its speed when the target moves, and never overshoots.

/// How fast it reaches the target. It takes about 100 ms to scroll a few rows.
const STIFFNESS: f64 = 40.0;

/// Time is not measured, so that the same input makes the same animation.
const STEPS_PER_TICK: usize = 4;
const STEP_SECS: f64 = 1.0 / 60.0 / STEPS_PER_TICK as f64;

/// Stop when it is closer than this number of rows.
const SNAP_DISTANCE: f64 = 0.5;

pub struct Scroller {
    target: i64,
    shown: f64,
    /// Rows per second.
    velocity: f64,
    max: i64,
}

impl Scroller {
    pub fn new() -> Scroller {
        Scroller {
            target: 0,
            shown: 0.0,
            velocity: 0.0,
            max: 0,
        }
    }

    /// Returns the top row after the animation.
    pub fn target(&self) -> usize {
        self.target as usize
    }

    /// Returns the top row to draw now.
    pub fn top(&self) -> usize {
        self.shown.floor().clamp(0.0, self.max as f64) as usize
    }

    pub fn is_moving(&self) -> bool {
        self.shown != self.target as f64
    }

    pub fn scroll_by(&mut self, rows: i64) {
        self.target = (self.target + rows).clamp(0, self.max);
    }

    pub fn scroll_to(&mut self, row: usize) {
        self.target = (row as i64).clamp(0, self.max);
    }

    /// Sets the last top row, and stops the animation.
    pub fn set_max(&mut self, max: usize) {
        self.max = max as i64;
        self.scroll_by(0);
        self.finish();
    }

    /// Skips the rest of the animation.
    pub fn finish(&mut self) {
        self.shown = self.target as f64;
        self.velocity = 0.0;
    }

    /// Advances the animation by a frame (1/60 seconds).
    pub fn tick(&mut self) {
        for _ in 0..STEPS_PER_TICK {
            let distance = self.target as f64 - self.shown;
            if distance.abs() < SNAP_DISTANCE {
                self.finish();
                return;
            }

            let pull = STIFFNESS * STIFFNESS * distance;
            let friction = 2.0 * STIFFNESS * self.velocity;
            self.velocity += (pull - friction) * STEP_SECS;
            self.shown += self.velocity * STEP_SECS;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn scroller(max: usize) -> Scroller {
        let mut scroller = Scroller::new();
        scroller.set_max(max);
        scroller
    }

    /// Returns the top row of each frame until it stops.
    fn frames(scroller: &mut Scroller) -> Vec<usize> {
        let mut tops = Vec::new();
        while scroller.is_moving() {
            scroller.tick();
            tops.push(scroller.top());
            assert!(tops.len() < 100, "does not stop");
        }

        tops
    }

    #[test]
    fn deterministic() {
        let mut a = scroller(100);
        let mut b = scroller(100);
        a.scroll_by(20);
        b.scroll_by(20);
        assert_eq!(frames(&mut a), frames(&mut b));
    }

    #[test]
    fn eases_in_and_out_without_overshoot() {
        let mut scroller = scroller(1000);
        scroller.scroll_by(100);
        let tops = frames(&mut scroller);
        assert_eq!(tops.last(), Some(&100));

        let mut steps = Vec::new();
        for i in 1..tops.len() {
            assert!(tops[i] >= tops[i - 1]);
            steps.push(tops[i] - tops[i - 1]);
        }

        let fastest = steps.iter().max().unwrap();
        assert!(tops[0] < *fastest);
        assert!(steps.last().unwrap() < fastest);
    }

    #[test]
    fn a_row_is_quick() {
        let mut scroller = scroller(10);
        scroller.scroll_by(1);
        assert!(frames(&mut scroller).len() <= 4);
        assert_eq!(scroller.top(), 1);
    }

    #[test]
    fn changes_direction() {
        let mut scroller = scroller(100);
        scroller.scroll_by(50);
        for _ in 0..4 {
            scroller.tick();
        }

        scroller.scroll_to(0);
        assert_eq!(frames(&mut scroller).last(), Some(&0));
    }

    #[test]
    fn clamps() {
        let mut scroller = scroller(10);
        scroller.scroll_by(-5);
        assert_eq!(scroller.target(), 0);
        scroller.scroll_by(99);
        assert_eq!(scroller.target(), 10);
        scroller.scroll_by(-1);
        assert_eq!(scroller.target(), 9);

        // Fewer rows than before.
        scroller.set_max(3);
        assert_eq!(scroller.top(), 3);
        assert!(!scroller.is_moving());
    }
}
