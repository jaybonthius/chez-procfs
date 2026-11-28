# chez-procfs

Linux's `/proc` for Chez Scheme 10.4.1, parsed into records in base units: bytes, seconds, ratios. A handle holds only the root it reads, so a program reads a copied tree as easily as the machine's own, and the library keeps no state: a rate is the caller's, from two readings it kept. It needs [chez-host](https://github.com/jaybonthius/chez-host) and no C of its own.

```scheme
(import (chezscheme) (procfs))

(define fs (make-procfs))
(define before (car (procfs-cpu-times fs)))
(sleep (make-time 'time-duration 0 1))
(cpu-times-usage before (car (procfs-cpu-times fs)))    ; 0.12

(proc-stat-name (procfs-process-stat fs 1))             ; "systemd"
(procfs-process-io fs 1)                                ; raises &i/o-file-protection for another user's process
(procfs-process-stat fs 999999)                         ; #f
```

Every reader takes the handle first and returns `#f` when its file is absent, as when the process has ended. One that is refused raises `&i/o-file-protection`, any other failure `&i/o-filename`, and a bad argument `&assertion`. Times are exact seconds, sizes exact bytes and ratios exact; only `cpu-times-usage` and `cpu-times-shares` return flonums. A malformed number raises an error naming the reader.

| Form | What it reads and returns |
|---|---|
| `(make-procfs)`, `(make-procfs root)`, `procfs?`, `procfs-root` | a handle on `/proc`, or on `root`, which must name a directory |
| `(procfs-cpu-times fs)` | `stat`: `cpu-times` records, the whole machine's first (`cpu-times-cpu` is `#f`), then one per online processor: `-user`, `-nice`, `-system`, `-idle`, `-iowait`, `-irq`, `-softirq`, `-steal`, `-guest`, `-guest-nice` in seconds. `make-cpu-times` builds one |
| `(cpu-times-usage before after)` | the busy share of the time between two readings, a flonum, or `#f` when no time passed. `guest` is already in `user`; a field that went down, as `iowait` may, counts as no time |
| `(cpu-times-shares before after)` | each mode's share of the time between two readings, `((user . r) (nice . r) (system . r) (idle . r) (iowait . r) (irq . r) (softirq . r) (steal . r))` as flonums that sum to 1, with the total and the rules `cpu-times-usage` uses; `#f` when no time passed |
| `(procfs-kernel-stat fs)` | `stat`: `kernel-stat-context-switches`, `-forks`, `-running`, `-blocked`, and `-boot-time` in seconds since the epoch |
| `(procfs-meminfo fs)`, `(procfs-vmstat fs)` | `meminfo` and `vmstat` as association lists of symbols such as `mem-total` and `huge-pages-total`; values in kB become bytes |
| `(procfs-swaps fs)` | `swaps`: `swap-file`, `-type`, `-size`, `-used` (bytes), `-priority` |
| `(procfs-loadavg fs)` | `loadavg`: `loadavg-one`, `-five`, `-fifteen`, `-running`, `-total`, `-last-pid` |
| `(procfs-uptime fs)` | `uptime`: `uptime-up` and `uptime-idle` in seconds |
| `(procfs-cpu-pressure fs)`, `(procfs-memory-pressure fs)`, `(procfs-io-pressure fs)`, `(pressure-read file)` | `pressure/*`, or any file in that format: `pressure-some` and `pressure-full`, each a `pressure-line` of `-avg10`, `-avg60`, `-avg300` (ratios) and `-total` (seconds); `pressure-full` is `#f` when the file has no `full` line |
| `(procfs-disk-stats fs)` | `diskstats`: `disk-stats` per device, `-name`, `-major`, `-minor`, `-reads-completed`, `-bytes-read`, `-read-time`, `-writes-completed`, `-bytes-written`, `-write-time`, `-in-flight`, `-io-time` and the rest; sectors are 512 bytes; columns an older kernel lacks are `#f` |
| `(procfs-net-dev fs)` | `net/dev`, in the reading process's network namespace: `net-counters-interface`, `-rx-bytes`, `-rx-packets`, … `-tx-compressed` |
| `(procfs-mounts fs)` | `self/mountinfo`: `mount-id`, `-parent`, `-major`, `-minor`, `-root`, `-point`, `-options`, `-fstype`, `-source` |
| `(procfs-cpuinfo fs)` | `cpuinfo`: one association list of strings per processor, keys as the file spells them, since they differ by architecture |
| `(procfs-filesystems fs)` | `filesystems`: `(name . nodev?)` per file-system type |
| `(procfs-tty-name fs tty)` | the name of tty number `tty`, from `tty/drivers` as Emacs names it, the driver's path with the minor number appended (`"/dev/pts3"`); `#f` for 0 |
| `(procfs-pids fs)` | the numeric entries, ascending |
| `(procfs-process-stat fs pid)` | `PID/stat`: `proc-stat-pid`, `-name` (between the first `(` and the last `)`), `-state` (a character), `-parent`, `-group`, `-session`, `-tty`, `-foreground-group`, `-flags`, `-minor-faults`, `-children-minor-faults`, `-major-faults`, `-children-major-faults`, `-user-time`, `-system-time`, `-children-user-time`, `-children-system-time`, `-priority`, `-nice`, `-threads`, `-start-time` (seconds since boot), `-virtual`, `-resident` (bytes), `-processor`, `-realtime-priority`, `-policy`, `-block-io-time`, `-guest-time` |
| `(procfs-process-statm fs pid)` | `PID/statm`: `proc-statm-size`, `-resident`, `-shared`, `-text`, `-data` in bytes |
| `(procfs-process-status fs pid)` | `PID/status` as an association list: `uid` and `gid` are lists of the real, effective, saved and file-system ids; values in kB become bytes, decimal integers numbers, the rest strings |
| `(procfs-process-command-line fs pid)` | `PID/cmdline` as a list of strings, `()` for a kernel thread |
| `(procfs-process-cgroup fs pid)` | `PID/cgroup`: `process-cgroup-hierarchy`, `-controllers` (strings), `-path` per line |
| `(procfs-process-io fs pid)` | `PID/io`: `proc-io-characters-read`, `-characters-written`, `-read-calls`, `-write-calls`, `-bytes-read`, `-bytes-written`, `-cancelled-bytes-written`; refused for another user's process |
| `(procfs-process-smaps-rollup fs pid)` | `PID/smaps_rollup` as an association list in bytes; refused for another user's process |
| `(procfs-process-link fs pid link)` | the target of `PID/cwd`, `exe` or `root`, named `(process-link cwd)` |
| `(procfs-process-drm-clients fs pid)` | the DRM clients in `PID/fdinfo`, one per client id: `drm-client-driver`, `-pdev`, `-id`, `-engines` (`(name . seconds)`), `-memory` (`(region . bytes)`) |

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The tests read trees copied from a machine into `tests/fixtures/`, and the machine itself. They need [chez-host](https://github.com/jaybonthius/chez-host) and [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `HOST_DIR` and `TEST_DIR`. Programs import `(procfs)` with `--libdirs /path/to/chez-procfs/src::/path/to/chez-procfs/build/obj/src` and chez-host's directories. `CAP` prefixes every build and test process.
