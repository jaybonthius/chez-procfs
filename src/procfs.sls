(library (procfs)
  (export
    ;; Handles
    make-procfs procfs? procfs-root

    ;; The machine
    procfs-cpu-times make-cpu-times cpu-times? cpu-times-cpu cpu-times-user cpu-times-nice cpu-times-system cpu-times-idle
    cpu-times-iowait cpu-times-irq cpu-times-softirq cpu-times-steal cpu-times-guest cpu-times-guest-nice
    cpu-times-usage cpu-times-shares
    procfs-kernel-stat kernel-stat? kernel-stat-context-switches kernel-stat-forks kernel-stat-running
    kernel-stat-blocked kernel-stat-boot-time
    procfs-meminfo procfs-vmstat
    procfs-swaps swap? swap-file swap-type swap-size swap-used swap-priority
    procfs-loadavg loadavg? loadavg-one loadavg-five loadavg-fifteen loadavg-running loadavg-total loadavg-last-pid
    procfs-uptime uptime? uptime-up uptime-idle
    procfs-cpu-pressure procfs-memory-pressure procfs-io-pressure pressure-read
    pressure? pressure-some pressure-full
    pressure-line? pressure-line-avg10 pressure-line-avg60 pressure-line-avg300 pressure-line-total
    procfs-disk-stats disk-stats? disk-stats-major disk-stats-minor disk-stats-name disk-stats-reads-completed
    disk-stats-reads-merged disk-stats-bytes-read disk-stats-read-time disk-stats-writes-completed
    disk-stats-writes-merged disk-stats-bytes-written disk-stats-write-time disk-stats-in-flight disk-stats-io-time
    disk-stats-weighted-io-time disk-stats-discards-completed disk-stats-discards-merged disk-stats-bytes-discarded
    disk-stats-discard-time disk-stats-flushes disk-stats-flush-time
    procfs-net-dev net-counters? net-counters-interface
    net-counters-rx-bytes net-counters-rx-packets net-counters-rx-errors net-counters-rx-dropped
    net-counters-rx-fifo net-counters-rx-frame net-counters-rx-compressed net-counters-rx-multicast
    net-counters-tx-bytes net-counters-tx-packets net-counters-tx-errors net-counters-tx-dropped
    net-counters-tx-fifo net-counters-tx-collisions net-counters-tx-carrier net-counters-tx-compressed
    procfs-mounts mount? mount-id mount-parent mount-major mount-minor mount-root mount-point mount-options
    mount-fstype mount-source
    procfs-cpuinfo procfs-filesystems procfs-tty-name

    ;; Processes
    procfs-pids
    procfs-process-stat proc-stat? proc-stat-pid proc-stat-name proc-stat-state proc-stat-parent proc-stat-group
    proc-stat-session proc-stat-tty proc-stat-foreground-group proc-stat-flags proc-stat-minor-faults
    proc-stat-children-minor-faults proc-stat-major-faults proc-stat-children-major-faults proc-stat-user-time
    proc-stat-system-time proc-stat-children-user-time proc-stat-children-system-time proc-stat-priority
    proc-stat-nice proc-stat-threads proc-stat-start-time proc-stat-virtual proc-stat-resident proc-stat-processor
    proc-stat-realtime-priority proc-stat-policy proc-stat-block-io-time proc-stat-guest-time
    procfs-process-statm proc-statm? proc-statm-size proc-statm-resident proc-statm-shared proc-statm-text
    proc-statm-data
    procfs-process-status procfs-process-command-line
    procfs-process-cgroup process-cgroup? process-cgroup-hierarchy process-cgroup-controllers process-cgroup-path
    procfs-process-io proc-io? proc-io-characters-read proc-io-characters-written proc-io-read-calls
    proc-io-write-calls proc-io-bytes-read proc-io-bytes-written proc-io-cancelled-bytes-written
    procfs-process-smaps-rollup
    procfs-process-link process-link
    procfs-process-drm-clients drm-client? drm-client-driver drm-client-pdev drm-client-id drm-client-engines
    drm-client-memory)
  (import (chezscheme) (host))

  (define-record-type (procfs new-procfs procfs?)
    (sealed #t)
    (fields root))

  (define make-procfs
    (case-lambda
      [() (make-procfs "/proc")]
      [(root)
       (unless (and (string? root) (file-directory? root))
         (assertion-violation 'make-procfs "not the path of a directory" root))
       (new-procfs root)]))

  (define (check-procfs who fs)
    (unless (procfs? fs) (assertion-violation who "not a procfs handle" fs)))

  (define (check-pid who pid)
    (unless (and (integer? pid) (exact? pid) (positive? pid))
      (assertion-violation who "not a process id" pid)))

  (define (path fs . parts)
    (apply string-append (procfs-root fs) (map (lambda (part) (string-append "/" part)) parts)))

  (define (read-in fs . parts) (host-read-file (apply path fs parts)))

  (define (process-file fs pid name) (read-in fs (number->string pid) name))

  ;; Parsing

  (define (split text separator?)
    (let ([n (string-length text)])
      (let loop ([i 0] [start 0] [acc '()])
        (cond
          [(fx= i n) (reverse (if (fx> i start) (cons (substring text start i) acc) acc))]
          [(separator? (string-ref text i))
           (loop (fx+ i 1) (fx+ i 1) (if (fx> i start) (cons (substring text start i) acc) acc))]
          [else (loop (fx+ i 1) start acc)]))))

  (define (lines text) (split text (lambda (c) (char=? c #\newline))))

  ;; cpuinfo separates processors with a blank line.
  (define (paragraphs text)
    (let loop ([start 0] [acc '()])
      (let find ([i start])
        (cond
          [(fx>= (fx+ i 1) (string-length text))
           (reverse (if (fx< start (string-length text)) (cons (substring text start (string-length text)) acc) acc))]
          [(and (char=? (string-ref text i) #\newline) (char=? (string-ref text (fx+ i 1)) #\newline))
           (loop (fx+ i 2) (cons (substring text start i) acc))]
          [else (find (fx+ i 1))]))))

  (define (words text) (split text char-whitespace?))

  (define (exact-number who s)
    (or (string->number (string-append "#e" s))
        (error who "not a number in a kernel file" s)))

  (define (string-index s c)
    (let loop ([i 0])
      (cond
        [(fx= i (string-length s)) #f]
        [(char=? (string-ref s i) c) i]
        [else (loop (fx+ i 1))])))

  (define (string-prefix? prefix s)
    (and (fx<= (string-length prefix) (string-length s))
         (string=? prefix (substring s 0 (string-length prefix)))))

  (define (trim s)
    (let loop ([start 0] [end (string-length s)])
      (cond
        [(and (fx< start end) (char-whitespace? (string-ref s start))) (loop (fx+ start 1) end)]
        [(and (fx< start end) (char-whitespace? (string-ref s (fx- end 1)))) (loop start (fx- end 1))]
        [else (substring s start end)])))

  (define (key->symbol key)
    (let ([out (open-output-string)] [n (string-length key)])
      (let loop ([i 0] [after-lower? #f])
        (when (fx< i n)
          (let ([c (string-ref key i)])
            (cond
              [(memv c '(#\_ #\( #\space))
               (unless (or (fx= i 0) (fx= i (fx- n 1))) (write-char #\- out))
               (loop (fx+ i 1) #f)]
              [(char=? c #\)) (loop (fx+ i 1) #f)]
              [(char-upper-case? c)
               (when after-lower? (write-char #\- out))
               (write-char (char-downcase c) out)
               (loop (fx+ i 1) #f)]
              [else (write-char c out) (loop (fx+ i 1) (char-lower-case? c))]))))
      (string->symbol (get-output-string out))))

  ;; A value may hold a colon, so a line splits at its first.
  (define (key-lines text)
    (fold-right
      (lambda (line acc)
        (let ([colon (string-index line #\:)])
          (if colon
              (cons (cons (substring line 0 colon) (trim (substring line (fx+ colon 1) (string-length line)))) acc)
              acc)))
      '() (lines text)))

  (define (decimal-integer? s)
    (and (fx> (string-length s) 0)
         (for-all char-numeric? (string->list s))
         (or (string=? s "0") (not (char=? (string-ref s 0) #\0)))))

  (define (kibibyte-value s)
    (let ([parts (words s)])
      (and (fx= (length parts) 2) (string=? (cadr parts) "kB") (decimal-integer? (car parts))
           (* 1024 (string->number (car parts))))))

  ;; Umask is written in octal with a leading zero, so a number written
  ;; with one stays text.
  (define (key-value s)
    (cond
      [(kibibyte-value s)]
      [(decimal-integer? s) (string->number s)]
      [else s]))

  ;; The machine

  (define-record-type cpu-times
    (sealed #t)
    (fields cpu user nice system idle iowait irq softirq steal guest guest-nice))

  (define (ticks->seconds ticks) (/ ticks (host-clock-ticks)))

  (define (cpu-line->times who parts)
    (let ([name (car parts)]
          [ticks (map (lambda (s) (exact-number who s)) (cdr parts))])
      (define (field i) (if (fx< i (length ticks)) (ticks->seconds (list-ref ticks i)) 0))
      (make-cpu-times (and (not (string=? name "cpu")) (string->number (substring name 3 (string-length name))))
                      (field 0) (field 1) (field 2) (field 3) (field 4) (field 5) (field 6) (field 7) (field 8)
                      (field 9))))

  (define (stat-lines fs)
    (let ([text (read-in fs "stat")])
      (and text (map words (lines text)))))

  (define (procfs-cpu-times fs)
    (check-procfs 'procfs-cpu-times fs)
    (let ([stat (stat-lines fs)])
      (and stat
           (map (lambda (parts) (cpu-line->times 'procfs-cpu-times parts))
                (filter (lambda (parts) (and (pair? parts) (string-prefix? "cpu" (car parts)))) stat)))))

  ;; guest and guest-nice are already counted in user and nice, so they are
  ;; no modes of their own; a field that went down, as iowait may, counts as
  ;; no time, as top and psutil count it.
  (define mode-fields
    (list (cons 'user cpu-times-user) (cons 'nice cpu-times-nice) (cons 'system cpu-times-system)
          (cons 'idle cpu-times-idle) (cons 'iowait cpu-times-iowait) (cons 'irq cpu-times-irq)
          (cons 'softirq cpu-times-softirq) (cons 'steal cpu-times-steal)))

  (define (mode-deltas who before after)
    (unless (cpu-times? before) (assertion-violation who "not CPU times" before))
    (unless (cpu-times? after) (assertion-violation who "not CPU times" after))
    (map (lambda (f) (cons (car f) (max 0 (- ((cdr f) after) ((cdr f) before))))) mode-fields))

  (define (cpu-times-usage before after)
    (let* ([deltas (mode-deltas 'cpu-times-usage before after)]
           [total (apply + (map cdr deltas))]
           [idle (+ (cdr (assq 'idle deltas)) (cdr (assq 'iowait deltas)))])
      (and (positive? total) (inexact (/ (- total idle) total)))))

  (define (cpu-times-shares before after)
    (let* ([deltas (mode-deltas 'cpu-times-shares before after)]
           [total (apply + (map cdr deltas))])
      (and (positive? total) (map (lambda (d) (cons (car d) (inexact (/ (cdr d) total)))) deltas))))

  (define-record-type kernel-stat
    (sealed #t)
    (fields context-switches forks running blocked boot-time))

  (define (procfs-kernel-stat fs)
    (check-procfs 'procfs-kernel-stat fs)
    (let ([stat (stat-lines fs)])
      (and stat
           (let ([value (lambda (key)
                          (let ([line (find (lambda (parts) (and (pair? parts) (string=? (car parts) key))) stat)])
                            (and line (exact-number 'procfs-kernel-stat (cadr line)))))])
             (make-kernel-stat (value "ctxt") (value "processes") (value "procs_running") (value "procs_blocked")
                               (value "btime"))))))

  (define (procfs-meminfo fs)
    (check-procfs 'procfs-meminfo fs)
    (let ([text (read-in fs "meminfo")])
      (and text
           (map (lambda (kv) (cons (key->symbol (car kv)) (key-value (cdr kv)))) (key-lines text)))))

  (define (procfs-vmstat fs)
    (check-procfs 'procfs-vmstat fs)
    (let ([text (read-in fs "vmstat")])
      (and text
           (map (lambda (parts) (cons (key->symbol (car parts)) (exact-number 'procfs-vmstat (cadr parts))))
                (filter (lambda (parts) (fx= (length parts) 2)) (map words (lines text)))))))

  (define-record-type swap
    (sealed #t)
    (fields file type size used priority))

  (define (procfs-swaps fs)
    (check-procfs 'procfs-swaps fs)
    (let ([text (read-in fs "swaps")])
      (and text
           (map (lambda (parts)
                  (make-swap (car parts) (cadr parts) (* 1024 (exact-number 'procfs-swaps (caddr parts)))
                             (* 1024 (exact-number 'procfs-swaps (cadddr parts))) (exact-number 'procfs-swaps (list-ref parts 4))))
                (filter (lambda (parts) (fx= (length parts) 5)) (cdr (map words (lines text))))))))

  (define-record-type loadavg
    (sealed #t)
    (fields one five fifteen running total last-pid))

  (define (procfs-loadavg fs)
    (check-procfs 'procfs-loadavg fs)
    (let ([text (read-in fs "loadavg")])
      (and text
           (let* ([parts (words text)] [tasks (split (list-ref parts 3) (lambda (c) (char=? c #\/)))])
             (make-loadavg (exact-number 'procfs-loadavg (car parts)) (exact-number 'procfs-loadavg (cadr parts)) (exact-number 'procfs-loadavg (caddr parts))
                           (exact-number 'procfs-loadavg (car tasks)) (exact-number 'procfs-loadavg (cadr tasks)) (exact-number 'procfs-loadavg (list-ref parts 4)))))))

  (define-record-type uptime
    (sealed #t)
    (fields up idle))

  (define (procfs-uptime fs)
    (check-procfs 'procfs-uptime fs)
    (let ([text (read-in fs "uptime")])
      (and text
           (let ([parts (words text)])
             (make-uptime (exact-number 'procfs-uptime (car parts)) (exact-number 'procfs-uptime (cadr parts)))))))

  (define-record-type pressure
    (sealed #t)
    (fields some full))

  (define-record-type pressure-line
    (sealed #t)
    (fields avg10 avg60 avg300 total))

  (define (pressure-line-of who parts)
    (let ([value (lambda (key)
                   (let ([part (find (lambda (p) (string-prefix? (string-append key "=") p)) (cdr parts))])
                     (exact-number who (substring part (fx+ (string-length key) 1) (string-length part)))))])
      (make-pressure-line (/ (value "avg10") 100) (/ (value "avg60") 100) (/ (value "avg300") 100)
                          (/ (value "total") 1000000))))

  (define (pressure-read file)
    (unless (string? file) (assertion-violation 'pressure-read "not a string" file))
    (read-pressure 'pressure-read file))

  (define (read-pressure who file)
    (let ([text (host-read-file file)])
      (and text
           (let ([found (lambda (scope)
                          (let ([parts (find (lambda (parts) (and (pair? parts) (string=? (car parts) scope)))
                                             (map words (lines text)))])
                            (and parts (pressure-line-of who parts))))])
             (make-pressure (found "some") (found "full"))))))

  (define (procfs-cpu-pressure fs)
    (check-procfs 'procfs-cpu-pressure fs)
    (read-pressure 'procfs-cpu-pressure (path fs "pressure" "cpu")))

  (define (procfs-memory-pressure fs)
    (check-procfs 'procfs-memory-pressure fs)
    (read-pressure 'procfs-memory-pressure (path fs "pressure" "memory")))

  (define (procfs-io-pressure fs)
    (check-procfs 'procfs-io-pressure fs)
    (read-pressure 'procfs-io-pressure (path fs "pressure" "io")))

  (define-record-type disk-stats
    (sealed #t)
    (fields major minor name reads-completed reads-merged bytes-read read-time writes-completed writes-merged
            bytes-written write-time in-flight io-time weighted-io-time discards-completed discards-merged
            bytes-discarded discard-time flushes flush-time))

  ;; Sectors are 512 bytes whatever the device's own size, and times are
  ;; milliseconds; columns a kernel does not write are #f.
  (define (procfs-disk-stats fs)
    (check-procfs 'procfs-disk-stats fs)
    (let ([text (read-in fs "diskstats")])
      (and text
           (map (lambda (parts)
                  (let ([n (lambda (i) (and (fx< i (length parts)) (exact-number 'procfs-disk-stats (list-ref parts i))))])
                    (define (bytes i) (let ([v (n i)]) (and v (* 512 v))))
                    (define (seconds i) (let ([v (n i)]) (and v (/ v 1000))))
                    (make-disk-stats (n 0) (n 1) (list-ref parts 2) (n 3) (n 4) (bytes 5) (seconds 6) (n 7) (n 8)
                                     (bytes 9) (seconds 10) (n 11) (seconds 12) (seconds 13) (n 14) (n 15) (bytes 16)
                                     (seconds 17) (n 18) (seconds 19))))
                (filter (lambda (parts) (fx>= (length parts) 14)) (map words (lines text)))))))

  (define-record-type net-counters
    (sealed #t)
    (fields interface rx-bytes rx-packets rx-errors rx-dropped rx-fifo rx-frame rx-compressed rx-multicast
            tx-bytes tx-packets tx-errors tx-dropped tx-fifo tx-collisions tx-carrier tx-compressed))

  (define (procfs-net-dev fs)
    (check-procfs 'procfs-net-dev fs)
    (let ([text (read-in fs "net" "dev")])
      (and text
           (fold-right
             (lambda (line acc)
               (let ([colon (string-index line #\:)])
                 (if colon
                     (cons (apply make-net-counters (trim (substring line 0 colon))
                                  (map (lambda (s) (exact-number 'procfs-net-dev s)) (words (substring line (fx+ colon 1) (string-length line)))))
                           acc)
                     acc)))
             '() (cddr (lines text))))))

  (define-record-type mount
    (sealed #t)
    (fields id parent major minor root point options fstype source))

  ;; mountinfo writes a space, tab, newline or backslash in a path as a
  ;; backslash and three octal digits.
  (define (unescape s)
    (let ([n (string-length s)] [out (open-output-string)])
      (let loop ([i 0])
        (cond
          [(fx= i n) (get-output-string out)]
          [(and (char=? (string-ref s i) #\\) (fx<= (fx+ i 4) n)
                (string->number (substring s (fx+ i 1) (fx+ i 4)) 8))
           => (lambda (code) (write-char (integer->char code) out) (loop (fx+ i 4)))]
          [else (write-char (string-ref s i) out) (loop (fx+ i 1))]))))

  (define (procfs-mounts fs)
    (check-procfs 'procfs-mounts fs)
    (let ([text (read-in fs "self" "mountinfo")])
      (and text
           (map (lambda (parts)
                  (let* ([device (split (list-ref parts 2) (lambda (c) (char=? c #\:)))]
                         [after (cdr (memp (lambda (p) (string=? p "-")) parts))])
                    (make-mount (exact-number 'procfs-mounts (car parts)) (exact-number 'procfs-mounts (cadr parts))
                                (exact-number 'procfs-mounts (car device)) (exact-number 'procfs-mounts (cadr device))
                                (unescape (list-ref parts 3)) (unescape (list-ref parts 4)) (list-ref parts 5)
                                (car after) (unescape (cadr after)))))
                (map words (lines text))))))

  (define (procfs-cpuinfo fs)
    (check-procfs 'procfs-cpuinfo fs)
    (let ([text (read-in fs "cpuinfo")])
      (and text
           (filter pair?
             (map (lambda (paragraph)
                    (map (lambda (kv) (cons (trim (car kv)) (cdr kv))) (key-lines paragraph)))
                  (paragraphs text))))))

  (define (procfs-filesystems fs)
    (check-procfs 'procfs-filesystems fs)
    (let ([text (read-in fs "filesystems")])
      (and text
           (map (lambda (parts)
                  (if (fx= (length parts) 2) (cons (cadr parts) #t) (cons (car parts) #f)))
                (filter pair? (map words (lines text)))))))

  ;; As Emacs names a tty: the driver's path with the minor number
  ;; appended. ps finds /dev/pts/3 by looking in /dev, which a tree of
  ;; /proc does not hold.
  (define (procfs-tty-name fs tty)
    (check-procfs 'procfs-tty-name fs)
    (unless (and (fixnum? tty) (fx>= tty 0)) (assertion-violation 'procfs-tty-name "not a tty number" tty))
    (and (not (fx= tty 0))
         (let ([text (read-in fs "tty" "drivers")]
               [major (fxand (fxsrl tty 8) #xfff)]
               [minor (fxior (fxand tty #xff) (fxsrl (fxand tty #xfff00000) 12))])
           (and text
                (exists
                  (lambda (parts)
                    (and (fx>= (length parts) 4)
                         (eqv? (string->number (caddr parts)) major)
                         (let* ([range (split (cadddr parts) (lambda (c) (char=? c #\-)))]
                                [low (string->number (car range))]
                                [high (if (null? (cdr range)) low (string->number (cadr range)))])
                           (and low high (<= low minor high)
                                (string-append (cadr parts) (number->string minor))))))
                  (map words (lines text)))))))

  ;; Processes

  (define (procfs-pids fs)
    (check-procfs 'procfs-pids fs)
    (sort <
      (fold-left
        (lambda (pids name)
          (if (and (fx> (string-length name) 0) (for-all char-numeric? (string->list name)))
              (cons (string->number name) pids)
              pids))
        '() (directory-list (procfs-root fs)))))

  (define-record-type proc-stat
    (sealed #t)
    (fields pid name state parent group session tty foreground-group flags minor-faults children-minor-faults
            major-faults children-major-faults user-time system-time children-user-time children-system-time
            priority nice threads start-time virtual resident processor realtime-priority policy block-io-time
            guest-time))

  ;; The name may hold spaces and parentheses, so it runs from the first
  ;; ( to the last ).
  (define (procfs-process-stat fs pid)
    (check-procfs 'procfs-process-stat fs)
    (check-pid 'procfs-process-stat pid)
    (let ([text (process-file fs pid "stat")])
      (and text
           (let* ([opening (string-index text #\()]
                  [close (let loop ([i (fx- (string-length text) 1)])
                           (if (char=? (string-ref text i) #\)) i (loop (fx- i 1))))]
                  [rest (list->vector (words (substring text (fx+ close 1) (string-length text))))]
                  [n (lambda (i) (exact-number 'procfs-process-stat (vector-ref rest i)))]
                  [ticks (lambda (i) (ticks->seconds (n i)))])
             (make-proc-stat (exact-number 'procfs-process-stat (trim (substring text 0 opening))) (substring text (fx+ opening 1) close)
                             (string-ref (vector-ref rest 0) 0) (n 1) (n 2) (n 3) (n 4) (n 5) (n 6) (n 7) (n 8)
                             (n 9) (n 10) (ticks 11) (ticks 12) (ticks 13) (ticks 14) (n 15) (n 16) (n 17)
                             (ticks 19) (n 20) (* (n 21) (host-page-size)) (n 36) (n 37) (n 38) (ticks 39)
                             (ticks 40))))))

  (define-record-type proc-statm
    (sealed #t)
    (fields size resident shared text data))

  (define (procfs-process-statm fs pid)
    (check-procfs 'procfs-process-statm fs)
    (check-pid 'procfs-process-statm pid)
    (let ([text (process-file fs pid "statm")])
      (and text
           (let ([pages (map (lambda (s) (* (exact-number 'procfs-process-statm s) (host-page-size))) (words text))])
             (make-proc-statm (list-ref pages 0) (list-ref pages 1) (list-ref pages 2) (list-ref pages 3)
                              (list-ref pages 5))))))

  (define (procfs-process-status fs pid)
    (check-procfs 'procfs-process-status fs)
    (check-pid 'procfs-process-status pid)
    (let ([text (process-file fs pid "status")])
      (and text
           (map (lambda (kv)
                  (let ([key (key->symbol (car kv))])
                    (cons key (if (memq key '(uid gid)) (map (lambda (s) (exact-number 'procfs-process-status s)) (words (cdr kv))) (key-value (cdr kv))))))
                (key-lines text)))))

  ;; Each argument ends with a NUL; a process that rewrote its arguments
  ;; may leave the last without one.
  (define (procfs-process-command-line fs pid)
    (check-procfs 'procfs-process-command-line fs)
    (check-pid 'procfs-process-command-line pid)
    (let ([text (process-file fs pid "cmdline")])
      (and text
           (let ([n (string-length text)])
             (let loop ([i 0] [start 0] [acc '()])
               (cond
                 [(fx= i n) (reverse (if (fx> i start) (cons (substring text start i) acc) acc))]
                 [(char=? (string-ref text i) #\nul) (loop (fx+ i 1) (fx+ i 1) (cons (substring text start i) acc))]
                 [else (loop (fx+ i 1) start acc)]))))))

  (define-record-type process-cgroup
    (sealed #t)
    (fields hierarchy controllers path))

  (define (procfs-process-cgroup fs pid)
    (check-procfs 'procfs-process-cgroup fs)
    (check-pid 'procfs-process-cgroup pid)
    (let ([text (process-file fs pid "cgroup")])
      (and text
           (map (lambda (line)
                  (let* ([hierarchy-end (string-index line #\:)]
                         [rest (substring line (fx+ hierarchy-end 1) (string-length line))]
                         [controllers-end (string-index rest #\:)])
                    (make-process-cgroup (exact-number 'procfs-process-cgroup (substring line 0 hierarchy-end))
                                         (split (substring rest 0 controllers-end) (lambda (c) (char=? c #\,)))
                                         (substring rest (fx+ controllers-end 1) (string-length rest)))))
                (lines text)))))

  (define-record-type proc-io
    (sealed #t)
    (fields characters-read characters-written read-calls write-calls bytes-read bytes-written
            cancelled-bytes-written))

  (define (procfs-process-io fs pid)
    (check-procfs 'procfs-process-io fs)
    (check-pid 'procfs-process-io pid)
    (let ([text (process-file fs pid "io")])
      (and text
           (let* ([pairs (key-lines text)]
                  [value (lambda (key) (exact-number 'procfs-process-io (cdr (assoc key pairs))))])
             (make-proc-io (value "rchar") (value "wchar") (value "syscr") (value "syscw") (value "read_bytes")
                           (value "write_bytes") (value "cancelled_write_bytes"))))))

  (define (procfs-process-smaps-rollup fs pid)
    (check-procfs 'procfs-process-smaps-rollup fs)
    (check-pid 'procfs-process-smaps-rollup pid)
    (let ([text (process-file fs pid "smaps_rollup")])
      (and text
           (fold-right
             (lambda (kv acc)
               (let ([bytes (kibibyte-value (cdr kv))])
                 (if bytes (cons (cons (key->symbol (car kv)) bytes) acc) acc)))
             '() (key-lines text)))))

  (define-enumeration process-link (cwd exe root) process-links)

  (define (procfs-process-link fs pid link)
    (check-procfs 'procfs-process-link fs)
    (check-pid 'procfs-process-link pid)
    (unless (enum-set-member? link (enum-set-universe (process-links)))
      (assertion-violation 'procfs-process-link "not a process-link" link))
    (host-read-link (path fs (number->string pid) (symbol->string link))))

  (define-record-type drm-client
    (sealed #t)
    (fields driver pdev id engines memory))

  (define (drm-size who s)
    (let ([parts (words s)])
      (* (exact-number who (car parts))
         (cond
           [(null? (cdr parts)) 1]
           [(string=? (cadr parts) "KiB") 1024]
           [(string=? (cadr parts) "MiB") 1048576]
           [else (error who "not a size in a DRM file" s)]))))

  ;; A DRM file can be open on several descriptors; the client id tells
  ;; the same client apart from another.
  (define (procfs-process-drm-clients fs pid)
    (check-procfs 'procfs-process-drm-clients fs)
    (check-pid 'procfs-process-drm-clients pid)
    (let ([folder (path fs (number->string pid) "fdinfo")])
      (and (file-directory? folder)
           (let loop ([names (sort string<? (directory-list folder))] [clients '()])
             (if (null? names)
                 (reverse clients)
                 (let* ([text (host-read-file (string-append folder "/" (car names)))]
                        [pairs (if text (key-lines text) '())]
                        [value (lambda (key) (let ([kv (assoc key pairs)]) (and kv (cdr kv))))]
                        [driver (value "drm-driver")]
                        [id (let ([v (value "drm-client-id")]) (and v (exact-number 'procfs-process-drm-clients v)))])
                   (loop (cdr names)
                         (if (and driver (not (exists (lambda (c) (eqv? (drm-client-id c) id)) clients)))
                             (cons (make-drm-client driver (value "drm-pdev") id
                                     (filter-map-prefix "drm-engine-" pairs
                                       (lambda (name v)
                                         (and (not (string-prefix? "capacity-" name))
                                              (/ (exact-number 'procfs-process-drm-clients (car (words v))) 1000000000))))
                                     (filter-map-prefix "drm-memory-" pairs (lambda (name v) (drm-size 'procfs-process-drm-clients v))))
                                   clients)
                             clients))))))))

  (define (filter-map-prefix prefix pairs convert)
    (fold-right
      (lambda (kv acc)
        (if (string-prefix? prefix (car kv))
            (let* ([name (substring (car kv) (string-length prefix) (string-length (car kv)))]
                   [v (convert name (cdr kv))])
              (if v (cons (cons (string->symbol name) v) acc) acc))
            acc))
      '() pairs))

  (record-writer (record-type-descriptor procfs)
    (lambda (fs p wr) (fprintf p "#<procfs ~a>" (procfs-root fs)))))
