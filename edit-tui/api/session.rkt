#lang racket

;;; api/session.rkt —— session / input / placement / find 能力面

(require (only-in "../core/ops/session.rkt"
                  world-alloc-req-id
                  world-register-io!
                  flash-world
                  input-active? input-open input-close input-insert input-backspace
                  input-delete input-left input-right input-home input-end input-paste
                  input-submit-dispatch
                  placement-active? placement-view-id placement-start placement-cancel
                  placement-commit placement-commit-to-pane placement-focus
                  find-open-prompt find-submit! find-current find-next! find-prev!)
         (only-in "../core/model/session.rkt"
                  input-state? input-state-active? input-state-pane-id
                  input-state-input-view input-state-status-view input-state-kind
                  input-state-prompt input-state-text input-state-cursor
                  find-state? find-state-query find-state-target-vid
                  find-state-target-version find-state-matches find-state-index))

(provide world-alloc-req-id
         world-register-io!
         flash-world
         input-active? input-open input-close input-insert input-backspace
         input-delete input-left input-right input-home input-end input-paste
         input-submit-dispatch
         placement-active? placement-view-id placement-start placement-cancel
         placement-commit placement-commit-to-pane placement-focus
         find-open-prompt find-submit! find-current find-next! find-prev!
         input-state? input-state-active? input-state-pane-id
         input-state-input-view input-state-status-view input-state-kind
         input-state-prompt input-state-text input-state-cursor
         find-state? find-state-query find-state-target-vid
         find-state-target-version find-state-matches find-state-index)
