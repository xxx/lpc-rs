//! A no-argument allocator command that jemalloc-ctl's typed accessors cannot express.

use std::{io, ptr::null_mut};

/// Release unused dirty pages from all arenas of the driver's jemalloc instance.
pub fn purge() -> io::Result<()> {
    // SAFETY: 4096 is MALLCTL_ARENAS_ALL in jemalloc 5.3. The purge command
    // accepts neither input nor output, and the name is a static C string.
    let code = unsafe {
        jemalloc_sys::mallctl(
            c"arena.4096.purge".as_ptr(),
            null_mut(),
            null_mut(),
            null_mut(),
            0,
        )
    };
    if code == 0 {
        Ok(())
    } else {
        Err(io::Error::from_raw_os_error(code))
    }
}
