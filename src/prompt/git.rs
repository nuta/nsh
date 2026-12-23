//! Git status for the prompt: the branch and the operation in progress.
//!
//! Everything is read straight from the files in the git directory, without
//! running `git`. `crate::prompt::watcher` tells when the git directory
//! changes, so that the prompt can be redrawn while waiting for input.
use std::ffi::OsStr;
use std::fs;
use std::os::unix::ffi::OsStrExt;
use std::path::Path;
use std::path::PathBuf;

/// The files in the git directory which tell an operation in progress,
/// checked in this order after the rebase directories (as git-prompt.sh does).
const MARKERS: [(&str, &str); 4] = [
    ("MERGE_HEAD", "merge"),
    ("CHERRY_PICK_HEAD", "cherry-pick"),
    ("REVERT_HEAD", "revert"),
    ("BISECT_LOG", "bisect"),
];

/// The number of hex digits shown for a detached HEAD.
const SHORT_HASH_LEN: usize = 7;

/// What the prompt shows about a repository.
#[derive(Debug, PartialEq)]
pub struct Info {
    /// The branch name, or the abbreviated commit if HEAD is detached.
    pub branch: Vec<u8>,
    /// The operation in progress, like `merge` or `rebase-i`.
    pub action: Option<&'static str>,
}

/// Finds the git directory of the repository `cwd` is in.
pub fn find_git_dir(cwd: &[u8]) -> Option<PathBuf> {
    let mut dir = Path::new(OsStr::from_bytes(cwd));
    loop {
        let dot_git = dir.join(".git");
        if let Ok(metadata) = fs::metadata(&dot_git) {
            // A `.git` file (in a linked worktree or a submodule) points to
            // the git directory.
            if metadata.is_dir() {
                return Some(dot_git);
            }

            return read_gitdir_file(dir, &dot_git);
        }

        let Some(parent) = dir.parent() else {
            return None;
        };

        dir = parent;
    }
}

/// Reads a `.git` file, which contains `gitdir: <path>`.
fn read_gitdir_file(dir: &Path, dot_git: &Path) -> Option<PathBuf> {
    let Ok(contents) = fs::read(dot_git) else {
        return None;
    };

    let path = contents.strip_prefix(b"gitdir: ")?.trim_ascii_end();

    // A relative path is relative to the directory containing the file.
    Some(dir.join(OsStr::from_bytes(path)))
}

/// Reads the branch and the operation in progress. Returns None if HEAD
/// cannot be understood.
pub fn read_info(git_dir: &Path) -> Option<Info> {
    let action = read_action(git_dir);

    // HEAD is detached while rebasing: show the branch being rebased.
    let mut branch = None;
    if let Some(head_name) = read_rebase_head_name(git_dir) {
        branch = branch_from_ref(&head_name);
    }

    if branch.is_none() {
        branch = read_head(git_dir);
    }

    let branch = branch?;
    Some(Info { branch, action })
}

/// Detects the operation in progress from the state git leaves behind.
fn read_action(git_dir: &Path) -> Option<&'static str> {
    let rebase_merge = git_dir.join("rebase-merge");
    if rebase_merge.is_dir() {
        if rebase_merge.join("interactive").exists() {
            return Some("rebase-i");
        }

        return Some("rebase-m");
    }

    let rebase_apply = git_dir.join("rebase-apply");
    if rebase_apply.is_dir() {
        if rebase_apply.join("rebasing").exists() {
            return Some("rebase");
        }

        if rebase_apply.join("applying").exists() {
            return Some("am");
        }

        return Some("am/rebase");
    }

    for (file, action) in MARKERS {
        if git_dir.join(file).exists() {
            return Some(action);
        }
    }

    None
}

/// Reads the ref of the branch being rebased, if a rebase is in progress.
fn read_rebase_head_name(git_dir: &Path) -> Option<Vec<u8>> {
    for dir in ["rebase-merge", "rebase-apply"] {
        if let Ok(contents) = fs::read(git_dir.join(dir).join("head-name")) {
            return Some(contents.trim_ascii_end().to_vec());
        }
    }

    None
}

/// Reads HEAD: the branch it points to, or the abbreviated commit.
fn read_head(git_dir: &Path) -> Option<Vec<u8>> {
    let Ok(contents) = fs::read(git_dir.join("HEAD")) else {
        return None;
    };

    let head = contents.trim_ascii_end();
    if let Some(name) = head.strip_prefix(b"ref: ") {
        return branch_from_ref(name);
    }

    // A detached HEAD is a commit hash.
    let short = head.get(..SHORT_HASH_LEN)?;
    Some(short.to_vec())
}

/// Returns the branch name of a ref like `refs/heads/main`.
fn branch_from_ref(name: &[u8]) -> Option<Vec<u8>> {
    // The reftable backend leaves this placeholder in HEAD: the real ref is
    // only in the reftable, which we do not read.
    if name == b"refs/heads/.invalid" {
        return None;
    }

    // `git rebase` writes `detached HEAD` when there is no branch.
    if !name.starts_with(b"refs/") {
        return None;
    }

    match name.strip_prefix(b"refs/heads/") {
        Some(branch) => Some(branch.to_vec()),
        None => Some(name.to_vec()),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A fake git directory in a temporary directory.
    struct Repo {
        root: PathBuf,
    }

    impl Repo {
        fn new(name: &str) -> Repo {
            let root = std::env::temp_dir().join(format!("nsh-git-{}-{}", name, std::process::id()));
            let _ = fs::remove_dir_all(&root);
            fs::create_dir_all(root.join(".git")).unwrap();
            Repo { root }
        }

        fn git_dir(&self) -> PathBuf {
            self.root.join(".git")
        }

        fn write(&self, path: &str, contents: &str) {
            let path = self.git_dir().join(path);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, contents).unwrap();
        }

        fn info(&self) -> Option<Info> {
            read_info(&self.git_dir())
        }
    }

    impl Drop for Repo {
        fn drop(&mut self) {
            let _ = fs::remove_dir_all(&self.root);
        }
    }

    fn info(branch: &str, action: Option<&'static str>) -> Option<Info> {
        Some(Info {
            branch: branch.as_bytes().to_vec(),
            action,
        })
    }

    #[test]
    fn finds_the_git_directory_upwards() {
        let repo = Repo::new("find");
        let sub = repo.root.join("a/b");
        fs::create_dir_all(&sub).unwrap();
        let found = find_git_dir(sub.as_os_str().as_bytes());
        assert_eq!(found, Some(repo.git_dir()));
    }

    #[test]
    fn follows_a_gitdir_file() {
        let repo = Repo::new("gitdir");
        let worktree = repo.root.join("wt");
        fs::create_dir_all(&worktree).unwrap();
        fs::write(worktree.join(".git"), "gitdir: ../.git/worktrees/wt\n").unwrap();
        let found = find_git_dir(worktree.as_os_str().as_bytes());
        assert_eq!(found, Some(worktree.join("../.git/worktrees/wt")));
    }

    #[test]
    fn reads_the_branch() {
        let repo = Repo::new("branch");
        repo.write("HEAD", "ref: refs/heads/feature/x\n");
        assert_eq!(repo.info(), info("feature/x", None));
    }

    #[test]
    fn reads_a_detached_head() {
        let repo = Repo::new("detached");
        repo.write("HEAD", "0123456789abcdef0123456789abcdef01234567\n");
        assert_eq!(repo.info(), info("0123456", None));
    }

    #[test]
    fn ignores_the_reftable_placeholder() {
        let repo = Repo::new("reftable");
        repo.write("HEAD", "ref: refs/heads/.invalid\n");
        assert_eq!(repo.info(), None);
    }

    #[test]
    fn detects_operations() {
        let repo = Repo::new("ops");
        repo.write("HEAD", "ref: refs/heads/main\n");
        repo.write("BISECT_LOG", "");
        assert_eq!(repo.info(), info("main", Some("bisect")));
        repo.write("MERGE_HEAD", "");
        assert_eq!(repo.info(), info("main", Some("merge")));
    }

    #[test]
    fn shows_the_branch_being_rebased() {
        let repo = Repo::new("rebase");
        repo.write("HEAD", "0123456789abcdef0123456789abcdef01234567\n");
        repo.write("rebase-merge/head-name", "refs/heads/topic\n");
        assert_eq!(repo.info(), info("topic", Some("rebase-m")));
        repo.write("rebase-merge/interactive", "");
        assert_eq!(repo.info(), info("topic", Some("rebase-i")));
    }

    #[test]
    fn detects_am() {
        let repo = Repo::new("am");
        repo.write("HEAD", "ref: refs/heads/main\n");
        repo.write("rebase-apply/applying", "");
        assert_eq!(repo.info(), info("main", Some("am")));
    }
}
