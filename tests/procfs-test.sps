(import (chezscheme) (test) (host) (procfs))

;; The fixtures were copied from a kernel whose clock ran at 100 ticks a
;; second, which their expected seconds assume.
(assert (= (host-clock-ticks) 100))

(define fixture (make-procfs "tests/fixtures/proc"))
(define synthetic (make-procfs "tests/fixtures/synthetic"))
(define machine (make-procfs))

(define (times user idle iowait guest)
  (let ([s (lambda (ticks) (/ ticks 100))])
    (make-cpu-times #f (s user) 0 0 (s idle) (s iowait) 0 0 0 (s guest) 0)))

(test "the aggregate CPU times come first, in seconds, then one record per online CPU in order"
  (let* ([all (procfs-cpu-times fixture)] [total (car all)])
    (check-equal? #f (cpu-times-cpu total))
    (check-equal? 490274462/100 (cpu-times-user total))
    (check-equal? 3502019795/100 (cpu-times-idle total))
    (check-equal? 10651/100 (cpu-times-guest total))
    (check-equal? (iota 16) (map cpu-times-cpu (cdr all)))))

(test "usage is the busy share of the time that passed, a flonum"
  (check-equal? 0.5 (cpu-times-usage (times 0 0 0 0) (times 100 100 0 0))))

(test "a field that went down counts as no time, and equal totals have no usage"
  (check-equal? 0.5 (cpu-times-usage (times 0 0 10 0) (times 100 100 0 0)))
  (check-equal? #f (cpu-times-usage (times 5 5 5 0) (times 5 5 5 0))))

(test "each mode's share of the time that passed, with the total usage divides by, so the shares sum to 1"
  (check-equal? '((user . 0.5) (nice . 0.0) (system . 0.0) (idle . 0.5) (iowait . 0.0) (irq . 0.0) (softirq . 0.0)
                  (steal . 0.0))
    (cpu-times-shares (times 0 0 10 0) (times 100 100 0 0)))
  (check-equal? #f (cpu-times-shares (times 5 5 5 0) (times 5 5 5 0)))
  (check-equal? '(user . 1.0) (car (cpu-times-shares (times 0 0 0 0) (times 50 0 0 50))))
  (let ([all (procfs-cpu-times fixture)])
    (check-compare (lambda (a b) (< (abs (- a b)) 1e-12)) 1.0
      (apply + (map cdr (cpu-times-shares (car all) (car (procfs-cpu-times (make-procfs "tests/fixtures/old-kernel"))))))))
  (check-raises assertion-violation? (cpu-times-shares 'before (times 0 0 0 0))))

(test "a malformed number names the reader that met it"
  (check-equal? 'procfs-loadavg
    (guard (c [(error? c) (condition-who c)]) (procfs-loadavg (make-procfs "tests/fixtures/malformed")))))

(test "guest time is inside user time, so it is not counted twice"
  (check-equal? 1.0 (cpu-times-usage (times 0 0 0 0) (times 50 0 0 50))))

(test "the kernel's counters and boot time"
  (let ([k (procfs-kernel-stat fixture)])
    (check (positive? (kernel-stat-context-switches k)))
    (check (positive? (kernel-stat-forks k)))
    (check (integer? (kernel-stat-boot-time k)))))

(test "meminfo values in kB are bytes, and a count stays a count"
  (let ([m (procfs-meminfo fixture)])
    (check-equal? (* 63556148 1024) (cdr (assq 'mem-total m)))
    (check-equal? 0 (cdr (assq 'huge-pages-total m)))))

(test "vmstat counters are integers"
  (check-equal? 172776215991 (cdr (assq 'pgfault (procfs-vmstat fixture)))))

(test "swaps are in bytes"
  (let ([s (car (procfs-swaps fixture))])
    (check-equal? "/swapfile" (swap-file s))
    (check-equal? (* 2097148 1024) (swap-size s))
    (check-equal? -2 (swap-priority s))))

(test "load averages are exact, with the running, total and last process counts"
  (let ([l (procfs-loadavg fixture)])
    (check-equal? '(533/100 239/50 509/100 1 3773 3067435)
      (list (loadavg-one l) (loadavg-five l) (loadavg-fifteen l) (loadavg-running l) (loadavg-total l)
            (loadavg-last-pid l)))))

(test "uptime is in seconds"
  (check-equal? 259689565/100 (uptime-up (procfs-uptime fixture))))

(test "pressure averages are ratios and its total is in seconds; a zero full line reads 0, a missing one #f"
  (let ([io (procfs-io-pressure fixture)])
    (check-equal? 773/10000 (pressure-line-avg10 (pressure-some io)))
    (check-equal? 14045466413/1000000 (pressure-line-total (pressure-some io)))
    (check (pressure-line? (pressure-full io))))
  (check-equal? 0 (pressure-line-avg10 (pressure-full (procfs-cpu-pressure fixture))))
  (let ([cpu (procfs-cpu-pressure synthetic)])
    (check-equal? 3/200 (pressure-line-avg10 (pressure-some cpu)))
    (check-equal? #f (pressure-full cpu)))
  (check (pressure? (pressure-read "tests/fixtures/proc/pressure/memory"))))

(test "a kernel without pressure information gives #f"
  (let ([old (make-procfs "tests/fixtures/old-kernel")])
    (check-equal? #f (procfs-cpu-pressure old))
    (check-equal? #f (procfs-memory-pressure old))
    (check-equal? #f (procfs-io-pressure old))))

(test "a process's stat: its name between the first ( and the last ), times in seconds, resident memory in bytes"
  (let ([s (procfs-process-stat fixture 1483)])
    (check-equal? 1483 (proc-stat-pid s))
    (check-equal? "(sd-pam)" (proc-stat-name s))
    (check-equal? 1447 (proc-stat-parent s))
    (check-equal? #\S (proc-stat-state s))
    (check-equal? 4281/100 (proc-stat-start-time s))
    (check-equal? (* 452 4096) (proc-stat-resident s))
    (check-equal? 23805952 (proc-stat-virtual s))
    (check-equal? -1 (proc-stat-foreground-group s))
    (check-equal? 54 (proc-stat-minor-faults s))
    (check-equal? 1 (proc-stat-threads s))))

(test "a name holding ) S 1 ( is read whole"
  (let ([s (procfs-process-stat synthetic 4242)])
    (check-equal? "a) S 1 (b" (proc-stat-name s))
    (check-equal? 1 (proc-stat-parent s))
    (check-equal? 3 (proc-stat-processor s))))

(test "every reader of a process that does not exist returns #f"
  (for-each
    (lambda (read) (check-equal? #f (read fixture 99999)))
    (list procfs-process-stat procfs-process-statm procfs-process-status procfs-process-command-line
          procfs-process-cgroup procfs-process-io procfs-process-smaps-rollup procfs-process-drm-clients
          (lambda (fs pid) (procfs-process-link fs pid (process-link cwd))))))

(test "on this machine the test's own process is listed and read"
  (let ([pid (get-process-id)] [pids (procfs-pids machine)])
    (check (memv pid pids))
    (check (let loop ([pids pids]) (or (null? (cdr pids)) (and (< (car pids) (cadr pids)) (loop (cdr pids))))))
    (check (member (proc-stat-name (procfs-process-stat machine pid)) '("scheme" "chez")))
    (check-equal? (current-directory) (procfs-process-link machine pid (process-link cwd)))))

(test "another user's process: the open files read, the protected ones raise a protection error"
  (check (proc-stat? (procfs-process-stat machine 1)))
  (check (proc-statm? (procfs-process-statm machine 1)))
  (check (pair? (procfs-process-status machine 1)))
  (check (list? (procfs-process-command-line machine 1)))
  (check (pair? (procfs-process-cgroup machine 1)))
  (check-raises i/o-file-protection-error? (procfs-process-io machine 1))
  (check-raises i/o-file-protection-error? (procfs-process-smaps-rollup machine 1)))

(test "status gives ids as lists, kB in bytes, and counts as numbers"
  (let ([s (procfs-process-status fixture 1483)])
    (check-equal? '(1000 1000 1000 1000) (cdr (assq 'uid s)))
    (check-equal? (* 872 1024) (cdr (assq 'vm-rss s)))
    (check-equal? 1 (cdr (assq 'threads s)))
    (check-equal? 1 (cdr (assq 'voluntary-ctxt-switches s)))
    (check-equal? "0002" (cdr (assq 'umask s)))
    (check-equal? "S (sleeping)" (cdr (assq 'state s)))))

(test "a kernel thread's command line is empty, and an empty argument is kept"
  (check-equal? '() (procfs-process-command-line fixture 2))
  (check-equal? '("(sd-pam)") (procfs-process-command-line fixture 1483))
  (check-equal? '("prog" "" "arg") (procfs-process-command-line synthetic 4243)))

(test "a process's cgroup v2 membership"
  (let ([groups (procfs-process-cgroup fixture 1483)])
    (check-equal? 1 (length groups))
    (check-equal? 0 (process-cgroup-hierarchy (car groups)))
    (check-equal? '() (process-cgroup-controllers (car groups)))
    (check-equal? "/user.slice/user-1000.slice/user@1000.service/init.scope" (process-cgroup-path (car groups)))))

(test "statm is in bytes"
  (let ([m (procfs-process-statm fixture 1483)])
    (check-equal? (* 5812 4096) (proc-statm-size m))
    (check-equal? (* 218 4096) (proc-statm-resident m))
    (check-equal? (* 337 4096) (proc-statm-data m))))

(test "disk counters: sectors become bytes and milliseconds seconds"
  (let ([d (find (lambda (d) (string=? (disk-stats-name d) "nvme0n1")) (procfs-disk-stats fixture))])
    (check-equal? '(259 0) (list (disk-stats-major d) (disk-stats-minor d)))
    (check-equal? (* 4014976346 512) (disk-stats-bytes-read d))
    (check-equal? 43990284/1000 (disk-stats-io-time d))
    (check-equal? (* 2817208753 512) (disk-stats-bytes-written d))
    (check-equal? 12449607/1000 (disk-stats-flush-time d))))

(test "network counters per interface"
  (let ([all (procfs-net-dev fixture)])
    (check (find (lambda (n) (string=? (net-counters-interface n) "lo")) all))
    (let ([wired (find (lambda (n) (string=? (net-counters-interface n) "enp2s0")) all)])
      (check-equal? 435283455038 (net-counters-rx-bytes wired))
      (check-equal? 2037512 (net-counters-rx-multicast wired))
      (check-equal? 321483715320 (net-counters-tx-bytes wired)))))

(test "mounts from mountinfo, after the optional fields"
  (let ([m (car (procfs-mounts fixture))])
    (check-equal? '(24 30 0 22) (list (mount-id m) (mount-parent m) (mount-major m) (mount-minor m)))
    (check-equal? "/sys" (mount-point m))
    (check-equal? "sysfs" (mount-fstype m))
    (check-equal? "sysfs" (mount-source m))
    (check-equal? "rw,nosuid,nodev,noexec,relatime" (mount-options m))))

(test "cpuinfo is one association list per processor, as the file spells its keys"
  (let ([info (procfs-cpuinfo fixture)])
    (check-equal? 16 (length info))
    (check-equal? "AMD Ryzen 9 7940HS w/ Radeon 780M Graphics" (cdr (assoc "model name" (car info))))
    (check-equal? "15" (cdr (assoc "processor" (list-ref info 15))))))

(test "the file systems the kernel knows, with whether each needs no device"
  (let ([types (procfs-filesystems fixture)])
    (check-equal? '("sysfs" . #t) (assoc "sysfs" types))
    (check-equal? '("ext4" . #f) (assoc "ext4" types))))

(test "a pty's name is the driver's path with the minor number, as Emacs names it; tty 0 has none"
  (check-equal? "/dev/pts3" (procfs-tty-name fixture (+ (* 136 256) 3)))
  (check-equal? "/dev/pts300" (procfs-tty-name fixture (+ (* 136 256) (bitwise-and 300 255) (* (bitwise-arithmetic-shift-right 300 8) 1048576))))
  (check-equal? #f (procfs-tty-name fixture 0)))

(test "a DRM client open on several descriptors is one client; engines are seconds and memory bytes"
  (let ([clients (procfs-process-drm-clients fixture 2087)])
    (check-equal? 1 (length clients))
    (check-equal? "amdgpu" (drm-client-driver (car clients)))
    (check-equal? 30 (drm-client-id (car clients)))
    (check-equal? "0000:c5:00.0" (drm-client-pdev (car clients)))
    (check-equal? 2904064 (cdr (assq 'vram (drm-client-memory (car clients))))))
  (let ([c (car (procfs-process-drm-clients synthetic 4242))])
    (check-equal? '((render . 5/2) (video . 0)) (drm-client-engines c))
    (check-equal? '((system . 3145728)) (drm-client-memory c)))
  (check-equal? '() (procfs-process-drm-clients synthetic 4243)))

(test "a handle reads under its root, which must be a directory"
  (check-equal? "tests/fixtures/proc" (procfs-root fixture))
  (check-equal? "/proc" (procfs-root machine))
  (check-raises assertion-violation? (make-procfs "tests/fixtures/proc/stat"))
  (check-raises assertion-violation? (make-procfs "tests/fixtures/missing"))
  (check-raises assertion-violation? (procfs-process-stat fixture 0))
  (check-raises assertion-violation? (procfs-process-link fixture 1 'home)))
