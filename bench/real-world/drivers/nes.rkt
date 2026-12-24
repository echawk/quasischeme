#lang racket/base
;; An NES emulator (CPU, picture and sound chips) without its window: 60 frames of
;; a small cartridge (nes-rom.py), then the machine's memory.
(require "timing.rkt")
(define (from file name) (dynamic-require (build-path (current-directory) file) name))
(define sys ((from "nes/system.rkt" 'make-nes)
             ((from "nes/mappers/nrom.rkt" 'make-nrom-mapper) ((from "cart/ines.rkt" 'load-rom) "rom.nes"))))
(define reset! (from "nes/system.rkt" 'nes-reset!))
(define run-frame! (from "nes/system.rkt" 'nes-run-frame!))
(mark! 'load)
(reset! sys)
(for ([i (in-range 60)]) (run-frame! sys))
(mark! 'run)
(define bus-read (from "lib/bus.rkt" 'bus-read))
(define bus ((from "nes/system.rkt" 'nes-cpu-bus) sys))
(for ([i (in-range #x400)]) (printf "~a " (bus-read bus i)))
(newline)
