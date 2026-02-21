;; title: comic_book_publishing_rights
;; version: 1.0.0
;; summary: Smart contract for Comic Book Publishing Rights

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-TERMS u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-publication-id uint u0)

(define-map publications
  { publication-id: uint }
  { title: (string-ascii 128), author: principal, publisher: principal, created-at: uint, royalty-percentage: uint }
)

(define-map rights-holders
  { publication-id: uint, holder: principal }
  { rights-type: (string-ascii 32), percentage: uint, active: bool }
)

(define-map publication-transfers
  { publication-id: uint, from: principal, to: principal }
  { transfer-date: uint, royalty-split: uint, approved: bool }
)

(define-read-only (get-publication (publication-id uint))
  (map-get? publications { publication-id: publication-id })
)

(define-read-only (get-rights-holder (publication-id uint) (holder principal))
  (map-get? rights-holders { publication-id: publication-id, holder: holder })
)

(define-read-only (get-total-publications)
  (var-get next-publication-id)
)

(define-public (register-publication (title (string-ascii 128)) (royalty-percentage uint))
  (let
    (
      (pub-id (var-get next-publication-id))
      (caller tx-sender)
    )
    (if (> royalty-percentage u100)
      (err ERR-INVALID-TERMS)
      (begin
        (map-set publications
          { publication-id: pub-id }
          { title: title, author: caller, publisher: caller, created-at: burn-block-height, royalty-percentage: royalty-percentage }
        )
        (map-set rights-holders
          { publication-id: pub-id, holder: caller }
          { rights-type: "full", percentage: u100, active: true }
        )
        (var-set next-publication-id (+ pub-id u1))
        (ok pub-id)
      )
    )
  )
)

(define-public (add-rights-holder (publication-id uint) (holder principal) (rights-type (string-ascii 32)) (percentage uint))
  (let
    (
      (publication (map-get? publications { publication-id: publication-id }))
      (caller tx-sender)
    )
    (if (is-none publication)
      (err ERR-NOT-FOUND)
      (if (not (is-eq caller (get author (unwrap-panic publication))))
        (err ERR-UNAUTHORIZED)
        (if (> percentage u100)
          (err ERR-INVALID-TERMS)
          (begin
            (map-set rights-holders
              { publication-id: publication-id, holder: holder }
              { rights-type: rights-type, percentage: percentage, active: true }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (transfer-publishing-rights (publication-id uint) (new-publisher principal) (royalty-split uint))
  (let
    (
      (publication (map-get? publications { publication-id: publication-id }))
      (caller tx-sender)
    )
    (if (is-none publication)
      (err ERR-NOT-FOUND)
      (if (not (is-eq caller (get publisher (unwrap-panic publication))))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set publication-transfers
            { publication-id: publication-id, from: caller, to: new-publisher }
            { transfer-date: burn-block-height, royalty-split: royalty-split, approved: false }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (revoke-rights (publication-id uint) (holder principal))
  (let
    (
      (publication (map-get? publications { publication-id: publication-id }))
      (caller tx-sender)
      (rights (map-get? rights-holders { publication-id: publication-id, holder: holder }))
    )
    (if (is-none publication)
      (err ERR-NOT-FOUND)
      (if (not (is-eq caller (get author (unwrap-panic publication))))
        (err ERR-UNAUTHORIZED)
        (if (is-none rights)
          (err ERR-NOT-FOUND)
          (begin
            (map-set rights-holders
              { publication-id: publication-id, holder: holder }
              { rights-type: (get rights-type (unwrap-panic rights)), percentage: (get percentage (unwrap-panic rights)), active: false }
            )
            (ok true)
          )
        )
      )
    )
  )
)
