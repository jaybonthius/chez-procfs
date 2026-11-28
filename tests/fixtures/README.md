# Fixtures

Each folder is laid out as `/proc` is.

- `proc/`: copied from a Linux 6.8 x86-64 machine with 16 processors, unedited. `1483` is a process named `(sd-pam)`, `2` the kernel thread `kthreadd`, and `2087/fdinfo` three descriptors of one amdgpu DRM client.
- `synthetic/`: written by hand from Linux's documentation, for what the machine did not have: a process whose name holds `) S 1 (` (`4242/stat`, `Documentation/filesystems/proc.rst`); DRM engine times and a size in MiB (`4242/fdinfo/3`, `Documentation/gpu/drm-usage-stats.rst`); a pressure file without a `full` line, as before Linux 5.13 (`pressure/cpu`, `Documentation/accounting/psi.rst`); a command line with an empty argument and a descriptor that is not DRM's (`4243`).
- `old-kernel/`: a kernel without pressure information: no `pressure/` folder.
- `malformed/`: a `loadavg` with a word where a number belongs, written by hand.
