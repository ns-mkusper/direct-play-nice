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

    pub(super) fn apply(&self, file: &File) -> Result<()> {
        let fd = file.as_raw_fd();
        let current = file.metadata()?;
        if (current.uid(), current.gid()) != (self.uid, self.gid)
            && unsafe { libc::fchown(fd, self.uid, self.gid) } != 0
        {
            return Err(std::io::Error::last_os_error()).context("preserving owner and group");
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
        if actual.uid() != self.uid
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
        Ok(())
    }

    pub(super) fn manifest(
        &self,
        hash: &[u8; 32],
        original_path: &[u8],
        dev: u64,
        ino: u64,
        size: u64,
    ) -> Value {
        fn hex(bytes: &[u8]) -> String {
            bytes.iter().map(|b| format!("{b:02x}")).collect()
        }
        json!({"version": 1, "original_path_hex": hex(original_path), "sha256": hex(hash), "dev": dev, "ino": ino, "size": size,
            "uid": self.uid, "gid": self.gid, "mode": self.mode,
            "atime": [self.atime, self.atime_ns], "mtime": [self.mtime, self.mtime_ns],
            "ctime_informational": [self.ctime, self.ctime_ns],
            "xattrs": self.attrs.iter().map(|(name, value)| json!({"name_hex": hex(name), "value_hex": hex(value)})).collect::<Vec<_>>() })
    }
}
