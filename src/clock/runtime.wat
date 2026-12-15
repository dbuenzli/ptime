;;---------------------------------------------------------------------------
;;   Copyright (c) 2026 The ptime programmers. All rights reserved.
;;   SPDX-License-Identifier: ISC
;;---------------------------------------------------------------------------

;; The primitives of Ptime_clock for wasm_of_ocaml, from the clock and the
;; time zone of wasm_of_ocaml's runtime: JavaScript's, or WASI's.

(module
   (import "env" "unix_gettimeofday"
      (func $unix_gettimeofday (param (ref eq)) (result (ref eq))))
   (import "env" "unix_gmtime"
      (func $unix_gmtime (param (ref eq)) (result (ref eq))))
   (import "env" "unix_localtime"
      (func $unix_localtime (param (ref eq)) (result (ref eq))))
   (import "env" "caml_copy_int64"
      (func $caml_copy_int64 (param i64) (result (ref eq))))
   (import "env" "caml_raise_sys_error"
      (func $caml_raise_sys_error (param (ref eq))))

   (type $block (array (mut (ref eq))))
   (type $float (struct (field f64)))

   (func $now_s (result f64)
      (struct.get $float 0
         (ref.cast (ref $float)
            (call $unix_gettimeofday (ref.i31 (i32.const 0))))))

   ;; The current time, as days since the epoch and picoseconds in the day.
   ;; The runtime's clock gives seconds as a float, precise to a fraction
   ;; of a microsecond for current dates, so the result is rounded to the
   ;; microsecond. With JavaScript, it is the millisecond of Date.now ().
   (func (export "ocaml_ptime_clock_now_d_ps")
      (param (ref eq)) (result (ref eq))
      (local $s f64) (local $us i64) (local $days i64) (local $rem_us i64)
      (local.set $s (call $now_s))
      ;; Not a number. Values out of range saturate, and fail the check of
      ;; Ptime's range below.
      (if (f64.ne (local.get $s) (local.get $s))
         (then (call $err)))
      (local.set $us
         (i64.trunc_sat_f64_s
            (f64.nearest (f64.mul (local.get $s) (f64.const 1e6)))))
      ;; Floored division by the microseconds in a day.
      (local.set $days
         (i64.div_s (local.get $us) (i64.const 86_400_000_000)))
      (local.set $rem_us
         (i64.rem_s (local.get $us) (i64.const 86_400_000_000)))
      (if (i64.lt_s (local.get $rem_us) (i64.const 0))
         (then
            (local.set $days (i64.sub (local.get $days) (i64.const 1)))
            (local.set $rem_us
               (i64.add (local.get $rem_us) (i64.const 86_400_000_000)))))
      ;; The day component of Ptime.min and Ptime.max.
      (if (i32.or
             (i64.lt_s (local.get $days) (i64.const -719528))
             (i64.gt_s (local.get $days) (i64.const 2932896)))
         (then (call $err)))
      (array.new_fixed $block 3 (ref.i31 (i32.const 0))
         (ref.i31 (i32.wrap_i64 (local.get $days)))
         (call $caml_copy_int64
            (i64.mul (local.get $rem_us) (i64.const 1_000_000)))))

   (func $err
      (call $caml_raise_sys_error
         (@string "Ptime_clock: can't represent the current timestamp")))

   ;; The clock's period is unknown.
   (func (export "ocaml_ptime_clock_period_d_ps")
      (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))

   ;; As the C stubs compute it on POSIX systems: the difference, in
   ;; minutes, between the local time and UTC, from the day of the year,
   ;; the hour and the minute that localtime and gmtime give.
   (func (export "ocaml_ptime_clock_current_tz_offset_s")
      (param (ref eq)) (result (ref eq))
      (local $t (ref eq)) (local $local (ref $block)) (local $utc (ref $block))
      (local $dd i32) (local $dm i32)
      (local.set $t
         (struct.new $float (f64.floor (call $now_s))))
      (local.set $local
         (ref.cast (ref $block) (call $unix_localtime (local.get $t))))
      (local.set $utc
         (ref.cast (ref $block) (call $unix_gmtime (local.get $t))))
      ;; The fields of Unix.tm, after the block's tag: tm_min is 2, tm_hour
      ;; 3 and tm_yday 8.
      (local.set $dd
         (i32.sub (call $field (local.get $local) (i32.const 8))
            (call $field (local.get $utc) (i32.const 8))))
      (local.set $dm
         (i32.add
            (i32.mul
               (i32.sub (call $field (local.get $local) (i32.const 3))
                  (call $field (local.get $utc) (i32.const 3)))
               (i32.const 60))
            (i32.sub (call $field (local.get $local) (i32.const 2))
               (call $field (local.get $utc) (i32.const 2)))))
      ;; The local time is a day ahead of UTC, or a day behind. A
      ;; difference of more than one day in tm_yday means that a year ends
      ;; between them.
      (if (i32.or (i32.eq (local.get $dd) (i32.const 1))
             (i32.lt_s (local.get $dd) (i32.const -1)))
         (then
            (local.set $dm (i32.add (local.get $dm) (i32.const 1440))))
         (else
            (if (i32.or (i32.eq (local.get $dd) (i32.const -1))
                   (i32.gt_s (local.get $dd) (i32.const 1)))
               (then
                  (local.set $dm
                     (i32.sub (local.get $dm) (i32.const 1440)))))))
      (array.new_fixed $block 2 (ref.i31 (i32.const 0))
         (ref.i31 (i32.mul (local.get $dm) (i32.const 60)))))

   (func $field (param $tm (ref $block)) (param $i i32) (result i32)
      (i31.get_s
         (ref.cast (ref i31)
            (array.get $block (local.get $tm) (local.get $i)))))
)
