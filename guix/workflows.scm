;;; Copyright © 2016, 2017, 2018 Roel Janssen <roel@gnu.org>
;;;
;;; This program is free software; you can redistribute it and/or modify it
;;; under the terms of the GNU General Public License as published by
;;; the Free Software Foundation; either version 3 of the License, or (at
;;; your option) any later version.
;;;
;;; This program is distributed in the hope that it will be useful, but
;;; WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

(define-module (guix workflows)
  #:use-module (guix processes)
  #:use-module (guix packages)
  #:use-module (guix workflows execution-order)
  #:use-module (guix workflows utils)
  #:use-module (guix records)
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 match)
  #:use-module (ice-9 format)
  #:use-module (srfi srfi-9 gnu)
  #:export (workflow
            workflow?
            workflow-name
            workflow-full-name
            workflow-version
            workflow-processes
            workflow-restrictions
            workflow-synopsis
            workflow-description

            print-workflow-record

            workflow-run-order
            workflow-prepare
            workflow-run

            workflow-individual-execution?
            workflow-internal-process-iterator))

;;; ---------------------------------------------------------------------------
;;; RECORD TYPES
;;; ---------------------------------------------------------------------------

(define-record-type* <workflow>
  workflow make-workflow
  workflow?

  ;; Basic information about the workflow
  (name                  workflow-name)
  (version               workflow-version               (default ""))
  (synopsis              workflow-synopsis              (default ""))
  (description           workflow-description           (default ""))

  ;; Processes are <process> record types.
  (processes             workflow-processes)

  ;; Processes can depend on each other.  By defining dependency pairs
  ;; in the form (A B) where A must be executed after B.
  (restrictions          workflow-restrictions          (default '()))

  ;; When processes are dynamically defined in a workflow (for example using
  ;; “map”), users cannot run each process individually.  The following
  ;; property is an on/off switch to enable users to run individual processes.
  (individual-execution? workflow-individual-execution? (default #t)))

(define (workflow-full-name arg)
  "Writes the name and version as a single string of PROCESS to PORT."
  (if (string= (workflow-version arg) "")
      (workflow-name arg)
      (string-append (workflow-name arg) "-" (workflow-version arg))))

(define (print-workflow workflow port)
  "Write a decent human-representation of a workflow of WORKFLOW to PORT."
  (simple-format port "#<workflow ~a>" (workflow-full-name workflow)))

(define (print-workflow-record workflow port)
  "Write a multi-line representation of PROC to PORT."
  (match workflow
    (($ <workflow> name version synopsis description)
     (format port (string-append "name: ~a~%version: ~a~%synopsis: ~a~%"
                                 "description: ~a~%processes: ~{~%  * ~a~}~%")
             name version synopsis description
             (map (lambda (proc)
                    (process-full-name proc))
                  (workflow-processes workflow))))))

(set-record-type-printer! <workflow> print-workflow)

;;; ---------------------------------------------------------------------------
;;; RUNNER FUNCTIONALITY
;;; ---------------------------------------------------------------------------

(define* (workflow-run-order workflow #:key (parallel? #t))
  "Returns a list of processes in WORKFLOW in the order in which the processes
can be executed.  When parallel? is set to #t, the list contains lists of
processes that can be executed in parallel."
  (let ((order-function (if parallel?
                            parallel-step-execution-order
                            sequential-execution-order)))
      (order-function (workflow-processes workflow)
                      (workflow-restrictions workflow))))

(define* (fold-workflow-processes workflow engine function #:key (parallel? #t))
  "Runs WORKFLOW using ENGINE."
  (let ((order (workflow-run-order workflow #:parallel? parallel?)))
    (if (not order)
        (simple-format #t "Sorry, I cannot determine the order in ~a~%"
                          "which to execute the processes.")
        (if parallel?
            (for-each (lambda (step)
                        (for-each (lambda (process)
                                    (function process engine
                                              #:stand-alone? #f
                                              #:workflow workflow))
                                  ;; By reversing the order of the processes in STEP
                                  ;; we keep the output order the same as the order
                                  ;; of the sequential function.
                                  (reverse step)))
                      order)
            (for-each (lambda (process)
                        (function process engine))
                      order)))))

(define* (workflow-prepare workflow engine #:key (parallel? #t))
  (fold-workflow-processes workflow engine process->script
                           #:parallel? parallel?))

(define* (workflow-run workflow engine #:key (parallel? #t))
  (fold-workflow-processes workflow engine process->script->run
                           #:parallel? parallel?))

;; This defines a closure that when called, returns a number upped by 1
;; since the previous call.  It is used to construct symbol names
;; for processes defined inside a workflow.
(define workflow-internal-process-iterator
  (let ((number 0))
    (lambda ()
      (set! number (1+ number))
      (number->string number))))
