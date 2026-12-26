//! Filesystem metadata for guarded Linux replacements.

use anyhow::{bail, Context, Result};
use serde_json::{json, Value};
use std::ffi::CString;
use std::fs::File;
use std::os::fd::AsRawFd;
use std::os::unix::fs::MetadataExt;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct FileMetadata {
    uid: u32,
    gid: u32,
    mode: u32,
    atime: i64,
    atime_ns: i64,
    mtime: i64,
    mtime_ns: i64,
    ctime: i64,
    ctime_ns: i64,
    attrs: Vec<(Vec<u8>, Vec<u8>)>,
}

// Only attributes visible to the service account can be copied and verified.
// Linux may hide privileged namespaces such as trusted.* from this account.
fn attrs(file: &File) -> Result<Vec<(Vec<u8>, Vec<u8>)>> {
    let fd = file.as_raw_fd();
    let size = unsafe { libc::flistxattr(fd, std::ptr::null_mut(), 0) };
    if size < 0 {
        return Err(std::io::Error::last_os_error()).context("listing file xattrs");
    }
    if size > 16 * 1024 * 1024 {
        bail!("file xattr list is too large");
    }
    let mut names = vec![0u8; size as usize];
    if size > 0 {
        let n = unsafe { libc::flistxattr(fd, names.as_mut_ptr().cast(), names.len()) };
        if n < 0 {
            return Err(std::io::Error::last_os_error()).context("reading file xattr names");
        }
        if n != size {
            bail!("file xattr names changed");
        }
    }
    let mut result = Vec::new();
    for name in names.split(|b| *b == 0).filter(|name| !name.is_empty()) {
        let c_name = CString::new(name)?;
        let size = unsafe { libc::fgetxattr(fd, c_name.as_ptr(), std::ptr::null_mut(), 0) };
        if size < 0 {
            return Err(std::io::Error::last_os_error()).context("reading file xattr size");
        }
        if size > 16 * 1024 * 1024 {
            bail!("file xattr is too large");
        }
        let mut value = vec![0u8; size as usize];
        let n =
            unsafe { libc::fgetxattr(fd, c_name.as_ptr(), value.as_mut_ptr().cast(), value.len()) };
        if n < 0 {
            return Err(std::io::Error::last_os_error()).context("reading file xattr");
        }
        if n != size {
            bail!("file xattr changed while reading");
        }
        result.push((name.to_vec(), value));
    }
    result.sort();
    Ok(result)
}

impl FileMetadata {
    pub(super) fn capture(file: &File) -> Result<Self> {
        let m = file.metadata()?;
        Ok(Self {
            uid: m.uid(),
            gid: m.gid(),
            mode: m.mode() & 0o7777,
            atime: m.atime(),
            atime_ns: m.atime_nsec(),
            mtime: m.mtime(),
            mtime_ns: m.mtime_nsec(),
            ctime: m.ctime(),
            ctime_ns: m.ctime_nsec(),
            attrs: attrs(file)?,
        })
    }

    fn fallback_mode_safe(&self) -> bool {
        let bits = self.mode & 0o7;
        self.mode & 0o7000 == 0
            && (self.mode >> 3) & 0o7 == bits
            && (self.mode >> 6) & 0o7 == bits
            && self
                .attrs
                .iter()
                .all(|(name, _)| name.starts_with(b"user."))
    }

    pub(super) fn apply(&self, file: &File) -> Result<u32> {
        let fd = file.as_raw_fd();
        let current = file.metadata()?;
        let mut expected_uid = self.uid;
        if (current.uid(), current.gid()) != (self.uid, self.gid)
            && unsafe { libc::fchown(fd, self.uid, self.gid) } != 0
        {
            let error = std::io::Error::last_os_error();
            // Equal permissions in all three classes prevent group membership
            // from changing ordinary mode-bit access for either owner. Unknown
            // non-user xattrs may encode other access rules, so reject them.
            let eligible = error.raw_os_error() == Some(libc::EPERM)
                && current.uid() == unsafe { libc::geteuid() }
                && current.uid() != self.uid
                && self.fallback_mode_safe();
            if !eligible {
                return Err(error).context("preserving owner and group");
            }
            if current.gid() != self.gid
                && unsafe { libc::fchown(fd, !0 as libc::uid_t, self.gid) } != 0
            {
                return Err(std::io::Error::last_os_error())
                    .context("preserving group for ownership fallback");
            }
            expected_uid = current.uid();
        }
        // Keep owner write permission while setting user xattrs. Apply the
        // access ACL last because it may remove that permission itself.
        if unsafe { libc::fchmod(fd, self.mode | 0o200) } != 0 {
            return Err(std::io::Error::last_os_error())
                .context("preparing file mode for metadata");
        }
        for (name, _) in attrs(file)? {
            if !self.attrs.iter().any(|(wanted, _)| *wanted == name) {
                let name = CString::new(name)?;
                if unsafe { libc::fremovexattr(fd, name.as_ptr()) } != 0 {
                    return Err(std::io::Error::last_os_error())
                        .context("removing unexpected candidate xattr");
                }
            }
        }
        for (name, value) in self
            .attrs
            .iter()
            .filter(|(name, _)| name.as_slice() != b"system.posix_acl_access")
            .chain(
                self.attrs
                    .iter()
                    .filter(|(name, _)| name.as_slice() == b"system.posix_acl_access"),
            )
        {
            let name = CString::new(name.as_slice())?;
            if unsafe { libc::fsetxattr(fd, name.as_ptr(), value.as_ptr().cast(), value.len(), 0) }
                != 0
            {
                return Err(std::io::Error::last_os_error())
                    .context("preserving file xattr or ACL");
            }
        }
        if unsafe { libc::fchmod(fd, self.mode) } != 0 {
            return Err(std::io::Error::last_os_error()).context("preserving file mode");
        }
        let times = [
            libc::timespec {
                tv_sec: self.atime,
                tv_nsec: self.atime_ns,
            },
            libc::timespec {
                tv_sec: self.mtime,
                tv_nsec: self.mtime_ns,
            },
        ];
        if unsafe { libc::futimens(fd, times.as_ptr()) } != 0 {
            return Err(std::io::Error::last_os_error()).context("preserving file timestamps");
        }
        let actual = file.metadata()?;
        if actual.uid() != expected_uid
            || actual.gid() != self.gid
            || actual.mode() & 0o7777 != self.mode
            || actual.atime() != self.atime
            || actual.atime_nsec() != self.atime_ns
            || actual.mtime() != self.mtime
            || actual.mtime_nsec() != self.mtime_ns
            || attrs(file)? != self.attrs
        {
            bail!("filesystem metadata could not be preserved exactly");
        }
        Ok(expected_uid)
    }

    pub(super) fn manifest(
        &self,
        hash: &[u8; 32],
        original_path: &[u8],
        dev: u64,
        ino: u64,
        size: u64,
        rollback_uid: u32,
    ) -> Value {
        fn hex(bytes: &[u8]) -> String {
            bytes.iter().map(|b| format!("{b:02x}")).collect()
        }
        json!({"version": 1, "original_path_hex": hex(original_path), "sha256": hex(hash), "dev": dev, "ino": ino, "size": size,
            "uid": self.uid, "original_uid": self.uid, "rollback_uid": rollback_uid,
            "expected_output_uid": rollback_uid, "gid": self.gid, "mode": self.mode,
            "atime": [self.atime, self.atime_ns], "mtime": [self.mtime, self.mtime_ns],
            "ctime_informational": [self.ctime, self.ctime_ns],
            "xattrs": self.attrs.iter().map(|(name, value)| json!({"name_hex": hex(name), "value_hex": hex(value)})).collect::<Vec<_>>() })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn fallback_rejects_unequal_permissions_special_bits_and_acl() {
        let file = tempfile::tempfile().unwrap();
        let mut metadata = FileMetadata::capture(&file).unwrap();
        metadata.attrs.clear();
        metadata.mode = 0o666;
        assert!(metadata.fallback_mode_safe());
        metadata
            .attrs
            .push((b"user.test".to_vec(), b"value".to_vec()));
        assert!(metadata.fallback_mode_safe());
        for mode in [0o644, 0o646, 0o4666, 0o2666, 0o1666] {
            metadata.mode = mode;
            assert!(!metadata.fallback_mode_safe(), "mode {mode:o}");
        }
        metadata.mode = 0o666;
        metadata
            .attrs
            .push((b"system.posix_acl_access".to_vec(), vec![]));
        assert!(!metadata.fallback_mode_safe());
        metadata.attrs.pop();
        metadata.attrs.push((b"security.selinux".to_vec(), vec![]));
        assert!(!metadata.fallback_mode_safe());
    }
}
