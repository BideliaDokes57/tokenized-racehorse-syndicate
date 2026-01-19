;; title: horse-tokenizer
;; version: 1.0.0
;; summary: Tokenizes racehorses for fractional ownership
;; description: Manages horse metadata, pedigree, ownership shares, transfers, and racing registration

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-HORSE-EXISTS (err u101))
(define-constant ERR-HORSE-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-SHARES (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-INVALID-RECIPIENT (err u105))
(define-constant ERR-ZERO-SHARES (err u106))
(define-constant ERR-EMPTY-STRING (err u107))
(define-constant ERR-INVALID-YEAR (err u108))

;; Data Variables
(define-data-var horse-nonce uint u0)
(define-data-var total-horses uint u0)
(define-data-var earnings-pool uint u0)

;; Data Maps

;; Horse registry
(define-map horse-registry
  { horse-id: uint }
  {
    name: (string-utf8 100),
    breed: (string-ascii 50),
    birth-year: uint,
    registration-number: (string-ascii 50),
    total-shares: uint,
    owner: principal,
    active: bool,
    total-earnings: uint,
    total-races: uint,
    wins: uint,
    created-at: uint
  }
)

;; Pedigree information
(define-map horse-pedigree
  { horse-id: uint }
  {
    sire: (string-utf8 100),
    dam: (string-utf8 100),
    grandsire-sire: (string-utf8 100),
    grandsire-dam: (string-utf8 100),
    color: (string-ascii 30),
    sex: (string-ascii 10)
  }
)

;; Ownership shares
(define-map ownership-shares
  { horse-id: uint, owner: principal }
  { shares: uint }
)

;; Race results
(define-map race-results
  { horse-id: uint, race-id: uint }
  {
    race-name: (string-utf8 100),
    race-date: uint,
    position: uint,
    earnings: uint,
    distance: uint,
    track: (string-utf8 100)
  }
)

;; Training costs
(define-map training-costs
  { horse-id: uint, period: uint }
  {
    feed-cost: uint,
    veterinary-cost: uint,
    trainer-fee: uint,
    facility-cost: uint,
    total-cost: uint,
    period-start: uint,
    period-end: uint
  }
)

;; Breeding rights
(define-map breeding-rights
  { horse-id: uint }
  {
    breeding-eligible: bool,
    stud-fee: uint,
    total-offspring: uint,
    breeding-seasons: uint
  }
)

;; Owner count for iteration
(define-map horse-owner-count
  { horse-id: uint }
  { count: uint }
)

(define-map horse-owners
  { horse-id: uint, index: uint }
  { owner: principal }
)

;; Public Functions

;; Tokenize a racehorse
(define-public (tokenize-horse
  (name (string-utf8 100))
  (breed (string-ascii 50))
  (birth-year uint)
  (registration-number (string-ascii 50))
  (total-shares uint)
  (sire (string-utf8 100))
  (dam (string-utf8 100))
  (color (string-ascii 30))
  (sex (string-ascii 10)))
  (let
    (
      (horse-id (+ (var-get horse-nonce) u1))
    )
    ;; Validations
    (asserts! (> (len name) u0) ERR-EMPTY-STRING)
    (asserts! (> (len breed) u0) ERR-EMPTY-STRING)
    (asserts! (> birth-year u1900) ERR-INVALID-YEAR)
    (asserts! (> (len registration-number) u0) ERR-EMPTY-STRING)
    (asserts! (> total-shares u0) ERR-ZERO-SHARES)
    
    ;; Register horse
    (map-set horse-registry
      { horse-id: horse-id }
      {
        name: name,
        breed: breed,
        birth-year: birth-year,
        registration-number: registration-number,
        total-shares: total-shares,
        owner: tx-sender,
        active: true,
        total-earnings: u0,
        total-races: u0,
        wins: u0,
        created-at: stacks-block-height
      }
    )
    
    ;; Store pedigree
    (map-set horse-pedigree
      { horse-id: horse-id }
      {
        sire: sire,
        dam: dam,
        grandsire-sire: u"",
        grandsire-dam: u"",
        color: color,
        sex: sex
      }
    )
    
    ;; Assign all shares to creator
    (map-set ownership-shares
      { horse-id: horse-id, owner: tx-sender }
      { shares: total-shares }
    )
    
    ;; Initialize owner count
    (map-set horse-owner-count
      { horse-id: horse-id }
      { count: u1 }
    )
    
    (map-set horse-owners
      { horse-id: horse-id, index: u0 }
      { owner: tx-sender }
    )
    
    ;; Initialize breeding rights
    (map-set breeding-rights
      { horse-id: horse-id }
      {
        breeding-eligible: false,
        stud-fee: u0,
        total-offspring: u0,
        breeding-seasons: u0
      }
    )
    
    ;; Update counters
    (var-set horse-nonce horse-id)
    (var-set total-horses (+ (var-get total-horses) u1))
    
    (ok horse-id)
  )
)

;; Transfer shares
(define-public (transfer-shares
  (horse-id uint)
  (amount uint)
  (recipient principal))
  (let
    (
      (sender tx-sender)
      (sender-balance (default-to u0 (get shares (map-get? ownership-shares { horse-id: horse-id, owner: sender }))))
      (recipient-balance (default-to u0 (get shares (map-get? ownership-shares { horse-id: horse-id, owner: recipient }))))
    )
    ;; Validations
    (asserts! (is-some (map-get? horse-registry { horse-id: horse-id })) ERR-HORSE-NOT-FOUND)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq sender recipient)) ERR-INVALID-RECIPIENT)
    (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-SHARES)
    
    ;; Update sender balance
    (if (is-eq sender-balance amount)
      (map-delete ownership-shares { horse-id: horse-id, owner: sender })
      (map-set ownership-shares
        { horse-id: horse-id, owner: sender }
        { shares: (- sender-balance amount) }
      )
    )
    
    ;; Update recipient balance
    (map-set ownership-shares
      { horse-id: horse-id, owner: recipient }
      { shares: (+ recipient-balance amount) }
    )
    
    ;; Add recipient to owner list if new
    (if (is-eq recipient-balance u0)
      (let
        (
          (owner-count (default-to u0 (get count (map-get? horse-owner-count { horse-id: horse-id }))))
        )
        (map-set horse-owners
          { horse-id: horse-id, index: owner-count }
          { owner: recipient }
        )
        (map-set horse-owner-count
          { horse-id: horse-id }
          { count: (+ owner-count u1) }
        )
      )
      true
    )
    
    (ok true)
  )
)

;; Record race result
(define-public (record-race-result
  (horse-id uint)
  (race-id uint)
  (race-name (string-utf8 100))
  (position uint)
  (earnings uint)
  (distance uint)
  (track (string-utf8 100)))
  (let
    (
      (horse-info (unwrap! (map-get? horse-registry { horse-id: horse-id }) ERR-HORSE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get owner horse-info)) ERR-NOT-AUTHORIZED)
    (asserts! (> (len race-name) u0) ERR-EMPTY-STRING)
    
    (map-set race-results
      { horse-id: horse-id, race-id: race-id }
      {
        race-name: race-name,
        race-date: stacks-block-height,
        position: position,
        earnings: earnings,
        distance: distance,
        track: track
      }
    )
    
    ;; Update horse stats
    (map-set horse-registry
      { horse-id: horse-id }
      (merge horse-info {
        total-earnings: (+ (get total-earnings horse-info) earnings),
        total-races: (+ (get total-races horse-info) u1),
        wins: (if (is-eq position u1) (+ (get wins horse-info) u1) (get wins horse-info))
      })
    )
    
    (ok true)
  )
)

;; Record training costs
(define-public (record-training-costs
  (horse-id uint)
  (period uint)
  (feed-cost uint)
  (veterinary-cost uint)
  (trainer-fee uint)
  (facility-cost uint))
  (let
    (
      (horse-info (unwrap! (map-get? horse-registry { horse-id: horse-id }) ERR-HORSE-NOT-FOUND))
      (total-cost (+ feed-cost (+ veterinary-cost (+ trainer-fee facility-cost))))
    )
    (asserts! (is-eq tx-sender (get owner horse-info)) ERR-NOT-AUTHORIZED)
    
    (map-set training-costs
      { horse-id: horse-id, period: period }
      {
        feed-cost: feed-cost,
        veterinary-cost: veterinary-cost,
        trainer-fee: trainer-fee,
        facility-cost: facility-cost,
        total-cost: total-cost,
        period-start: stacks-block-height,
        period-end: u0
      }
    )
    
    (ok true)
  )
)

;; Set breeding eligibility
(define-public (set-breeding-eligibility
  (horse-id uint)
  (eligible bool)
  (stud-fee uint))
  (let
    (
      (horse-info (unwrap! (map-get? horse-registry { horse-id: horse-id }) ERR-HORSE-NOT-FOUND))
      (breeding-info (unwrap! (map-get? breeding-rights { horse-id: horse-id }) ERR-HORSE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get owner horse-info)) ERR-NOT-AUTHORIZED)
    
    (map-set breeding-rights
      { horse-id: horse-id }
      (merge breeding-info {
        breeding-eligible: eligible,
        stud-fee: stud-fee
      })
    )
    
    (ok true)
  )
)

;; Update horse status
(define-public (update-horse-status (horse-id uint) (active bool))
  (let
    (
      (horse-info (unwrap! (map-get? horse-registry { horse-id: horse-id }) ERR-HORSE-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get owner horse-info)) ERR-NOT-AUTHORIZED)
    
    (map-set horse-registry
      { horse-id: horse-id }
      (merge horse-info { active: active })
    )
    
    (ok true)
  )
)

;; Read-Only Functions

;; Get horse information
(define-read-only (get-horse-info (horse-id uint))
  (map-get? horse-registry { horse-id: horse-id })
)

;; Get pedigree
(define-read-only (get-pedigree (horse-id uint))
  (map-get? horse-pedigree { horse-id: horse-id })
)

;; Get ownership shares
(define-read-only (get-shares (horse-id uint) (owner principal))
  (ok (default-to u0 (get shares (map-get? ownership-shares { horse-id: horse-id, owner: owner }))))
)

;; Get race result
(define-read-only (get-race-result (horse-id uint) (race-id uint))
  (map-get? race-results { horse-id: horse-id, race-id: race-id })
)

;; Get training costs
(define-read-only (get-training-costs (horse-id uint) (period uint))
  (map-get? training-costs { horse-id: horse-id, period: period })
)

;; Get breeding rights
(define-read-only (get-breeding-rights (horse-id uint))
  (map-get? breeding-rights { horse-id: horse-id })
)

;; Get total horses
(define-read-only (get-total-horses)
  (ok (var-get total-horses))
)

;; Get horse nonce
(define-read-only (get-horse-nonce)
  (ok (var-get horse-nonce))
)

;; Check if horse is active
(define-read-only (is-horse-active (horse-id uint))
  (match (map-get? horse-registry { horse-id: horse-id })
    horse-info (ok (get active horse-info))
    (ok false)
  )
)

;; Get owner count
(define-read-only (get-owner-count (horse-id uint))
  (ok (default-to u0 (get count (map-get? horse-owner-count { horse-id: horse-id }))))
)

