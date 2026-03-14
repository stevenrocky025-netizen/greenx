;; GreenX - Forest Carbon Marketplace
;; Simple, self-contained marketplace for verifiable reforestation credits.
;; - No cross-contract calls or trait usage
;; - Single-contract implementation
;; - Marketplace supports listing, buying, transfer, and retirement

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant CONTRACT-NAME "greenx-market")
(define-constant CONTRACT-VERSION "1.0.0")
(define-constant CONTRACT-SUMMARY "Forest Carbon Marketplace - Trade verifiable reforestation credits")

;; error codes
(define-constant ERR-NOT-ADMIN u100)
(define-constant ERR-ALREADY-INIT u101)
(define-constant ERR-NOT-VERIFIER u102)
(define-constant ERR-NOT-OWNER u103)
(define-constant ERR-NOT-FOUND u104)
(define-constant ERR-RETIRED u105)
(define-constant ERR-ALREADY-LISTED u106)
(define-constant ERR-NOT-LISTED u107)
(define-constant ERR-INSUFFICIENT-PAYMENT u108) ;; reserved
(define-constant ERR-TRANSFER-FAILED u109)
(define-constant ERR-ZERO u110)
(define-constant ERR-PRICE-ZERO u111)
(define-constant ERR-FEE-TOO-HIGH u112)
(define-constant ERR-NO-ADMIN u113)

(define-constant MAX-FEE-BIPS u10000) ;; 10000 bips = 100%

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; administrator for the contract (optional, must be initialized once)
(define-data-var admin (optional principal) none)

;; next unique credit ID to mint
(define-data-var next-id uint u1)

;; platform fee settings
(define-data-var fee-bips uint u200)                 ;; default 2%
(define-data-var fee-recipient (optional principal) none)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Non-fungible credit record split across two maps for compatibility
(define-map credit_owners (tuple (id uint)) (tuple (owner principal)))

(define-map credit_data (tuple (id uint)) (tuple (project-id (string-ascii 64)) (tonnes uint) (metadata (string-ascii 200)) (issued-at uint) (retired bool)))

;; Fixed-price listing by credit ID
(define-map listings (tuple (id uint)) (tuple (seller principal) (price uint) (available bool)))

;; Authorized verifiers allowed to mint credits
(define-map verifiers (tuple (who principal)) (tuple (ok bool)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers (private)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (require-admin)
  (match (var-get admin)
    admin-principal
      (if (is-eq tx-sender admin-principal)
          (ok true)
          (err ERR-NOT-ADMIN))
    (err ERR-NO-ADMIN)))

(define-private (require-verifier (who principal))
  (let ((entry (map-get? verifiers { who: who })))
    (match entry
      v (if (get ok v) (ok true) (err ERR-NOT-VERIFIER))
      (err ERR-NOT-VERIFIER))))

(define-private (credit-exists (id uint))
  (is-some (map-get? credit_owners { id: id })))

(define-private (ensure-credit-owner (id uint) (who principal))
(match (map-get? credit_owners { id: id })
    c (if (is-eq (get owner c) who) (ok true) (err ERR-NOT-OWNER))
    (err ERR-NOT-FOUND)))

(define-private (ensure-not-retired (id uint))
(match (map-get? credit_data { id: id })
    c (if (is-eq (get retired c) false) (ok true) (err ERR-RETIRED))
    (err ERR-NOT-FOUND)))

(define-private (is-listed (id uint))
  (let ((l (map-get? listings { id: id })))
    (match l
      v (and (is-eq (get available v) true) true)
      false)))

(define-private (ensure-not-listed (id uint))
  (let ((l (map-get? listings { id: id })))
    (match l
      v (if (is-eq (get available v) false) (ok true) (err ERR-ALREADY-LISTED))
      (ok true))))

(define-private (calc-fee (amount uint))
  (let ((b (var-get fee-bips)))
    (/ (* amount b) MAX-FEE-BIPS)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Admin functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (initialize-admin)
  (begin
    (if (is-some (var-get admin))
        (err ERR-ALREADY-INIT)
        (begin
          (var-set admin (some tx-sender))
          (ok true)))))

(define-public (set-fee-bips (bips uint))
  (begin
    (try! (require-admin))
    (if (> bips MAX-FEE-BIPS)
        (err ERR-FEE-TOO-HIGH)
        (begin (var-set fee-bips bips) (ok true)))))

(define-public (set-fee-recipient (recipient principal))
  (begin
    (try! (require-admin))
    (var-set fee-recipient (some recipient))
    (ok true)))

(define-public (clear-fee-recipient)
  (begin
    (try! (require-admin))
    (var-set fee-recipient none)
    (ok true)))

(define-public (add-verifier (who principal))
  (begin
    (try! (require-admin))
    (map-set verifiers { who: who } { ok: true })
    (ok true)))

(define-public (remove-verifier (who principal))
  (begin
    (try! (require-admin))
    (map-delete verifiers { who: who })
    (ok true)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Minting and credit management
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (mint-credit (to principal) (project-id (string-ascii 64)) (tonnes uint) (metadata (string-ascii 200)))
  (begin
    (try! (require-verifier tx-sender))
    (if (is-eq tonnes u0)
        (err ERR-ZERO)
        (let ((id (var-get next-id)))
(map-set credit_owners { id: id } { owner: to })
(map-set credit_data { id: id }
            { project-id: project-id,
              tonnes: tonnes,
              metadata: metadata,
              issued-at: block-height,
              retired: false })
          (var-set next-id (+ id u1))
          (ok id)))))

(define-public (update-metadata (id uint) (metadata (string-ascii 200)))
  (begin
    (try! (ensure-credit-owner id tx-sender))
    (try! (ensure-not-retired id))
(match (map-get? credit_data { id: id })
      c (begin
(map-set credit_data { id: id }
            { project-id: (get project-id c),
              tonnes: (get tonnes c),
              metadata: metadata,
              issued-at: (get issued-at c),
              retired: (get retired c) })
          (ok true))
      (err ERR-NOT-FOUND))))

(define-public (transfer (id uint) (to principal))
  (begin
    (try! (ensure-credit-owner id tx-sender))
    (try! (ensure-not-retired id))
    (try! (ensure-not-listed id))
(match (map-get? credit_owners { id: id })
      c (begin
(map-set credit_owners { id: id } { owner: to })
          (ok true))
      (err ERR-NOT-FOUND))))

(define-public (retire (id uint))
  (begin
    (try! (ensure-credit-owner id tx-sender))
(match (map-get? credit_data { id: id })
      c (if (is-eq (get retired c) true)
            (err ERR-RETIRED)
            (begin
              ;; mark as retired
(map-set credit_data { id: id }
                { project-id: (get project-id c),
                  tonnes: (get tonnes c),
                  metadata: (get metadata c),
                  issued-at: (get issued-at c),
                  retired: true })
              ;; cancel listing if any
              (let ((l (map-get? listings { id: id })))
                (match l
                  lv (if (is-eq (get available lv) true)
                          (map-set listings { id: id }
                            { seller: (get seller lv),
                              price: (get price lv),
                              available: false })
                          true)
                  true))
              (ok true)))
      (err ERR-NOT-FOUND))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Marketplace
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (list-for-sale (id uint) (price uint))
  (begin
    (try! (ensure-credit-owner id tx-sender))
    (try! (ensure-not-retired id))
    (if (is-eq price u0)
        (err ERR-PRICE-ZERO)
        (begin
          (map-set listings { id: id }
            { seller: tx-sender,
              price: price,
              available: true })
          (ok true)))))

(define-public (cancel-listing (id uint))
  (begin
    (let ((l (map-get? listings { id: id })))
      (match l
        lv (if (and (is-eq (get available lv) true)
                    (is-eq (get seller lv) tx-sender))
                (begin
                  (map-set listings { id: id }
                    { seller: (get seller lv),
                      price: (get price lv),
                      available: false })
                  (ok true))
                (err ERR-NOT-LISTED))
        (err ERR-NOT-LISTED)))))

(define-public (buy (id uint))
  (begin
    ;; verify listing exists and is active
    (let ((l (map-get? listings { id: id })))
      (match l
        lv (if (is-eq (get available lv) true)
                (let ((seller (get seller lv)) (price (get price lv)))
                  ;; verify credit exists, is owned by seller, and is not retired
                  (try! (ensure-credit-owner id seller))
                  (try! (ensure-not-retired id))
                  ;; compute fee and proceeds
                  (let ((fee (calc-fee price))
                        (maybe-fee-recipient (var-get fee-recipient)))
                    ;; transfer fee if any and recipient is set
                    (if (and (> fee u0) (is-some maybe-fee-recipient))
                        (let ((rcp (unwrap! maybe-fee-recipient (err ERR-TRANSFER-FAILED))))
                          (try! (stx-transfer? fee tx-sender rcp)))
                        true)
                    ;; transfer remaining proceeds to seller
                    (let ((proceeds (- price (calc-fee price))))
                      (try! (stx-transfer? proceeds tx-sender seller))
                      ;; transfer ownership
(match (map-get? credit_owners { id: id })
                        c (begin
(map-set credit_owners { id: id } { owner: tx-sender })
                            ;; mark listing unavailable
                            (map-set listings { id: id }
                              { seller: seller,
                                price: price,
                                available: false })
                            (ok true))
                        (err ERR-NOT-FOUND)))))
                (err ERR-NOT-LISTED))
        (err ERR-NOT-LISTED)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-admin)
  (var-get admin))

(define-read-only (get-fee-settings)
  { bips: (var-get fee-bips), recipient: (var-get fee-recipient) })

(define-read-only (is-verifier (who principal))
  (let ((entry (map-get? verifiers { who: who })))
    (match entry
      v (get ok v)
      false)))

(define-read-only (get-credit (id uint))
(let ((o (map-get? credit_owners { id: id }))
        (d (map-get? credit_data { id: id })))
    (if (and (is-some o) (is-some d))
        (let ((ov (unwrap-panic o)) (dv (unwrap-panic d)))
          (some {
            id: id,
            owner: (get owner ov),
            project-id: (get project-id dv),
            tonnes: (get tonnes dv),
            metadata: (get metadata dv),
            issued-at: (get issued-at dv),
            retired: (get retired dv)
          }))
        none)))

(define-read-only (get-listing (id uint))
  (map-get? listings { id: id }))

(define-read-only (get-owner-of (id uint))
(let ((c (map-get? credit_owners { id: id })))
    (match c
      cv (some (get owner cv))
      none)))

(define-read-only (get-next-id)
  (var-get next-id))

(define-read-only (get-total-supply)
  (let ((n (var-get next-id)))
    (if (<= n u1) u0 (- n u1))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Utilities and examples (no-op helpers to keep file self-documented)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (contract-info)
  { name: CONTRACT-NAME, version: CONTRACT-VERSION, summary: CONTRACT-SUMMARY })

;; End of greenx-market.clar
