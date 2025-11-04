(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-tournament-active (err u103))
(define-constant err-tournament-ended (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-invalid-participant (err u106))
(define-constant err-already-distributed (err u107))
(define-constant err-no-participants (err u108))
(define-constant err-tournament-cancelled (err u109))
(define-constant err-refund-failed (err u110))
(define-constant err-sponsor-exists (err u111))
(define-constant err-no-sponsorship (err u112))
(define-constant err-invalid-fee-rate (err u113))
(define-constant err-insufficient-revenue (err u114))
(define-constant err-invalid-distribution (err u115))

(define-data-var tournament-counter uint u0)
(define-data-var platform-fee-rate uint u500)
(define-data-var total-platform-revenue uint u0)

(define-map tournaments uint {
    name: (string-ascii 50),
    entry-fee: uint,
    max-participants: uint,
    current-participants: uint,
    prize-pool: uint,
    sponsor-pool: uint,
    platform-fee: uint,
    first-place-bps: uint,
    second-place-bps: uint,
    third-place-bps: uint,
    status: (string-ascii 20),
    winner: (optional principal),
    second-place: (optional principal),
    third-place: (optional principal),
    prizes-distributed: bool
})

(define-map tournament-participants { tournament-id: uint, participant: principal } {
    entry-paid: bool,
    placement: uint
})

(define-map participant-tournaments principal (list 100 uint))

(define-map tournament-sponsors { tournament-id: uint, sponsor: principal } {
    amount: uint,
    withdrawn: bool
})

(define-map sponsor-tournaments principal (list 50 uint))

(define-map tournament-manager uint principal)

(define-read-only (is-admin (tournament-id uint) (caller principal))
    (match (map-get? tournament-manager tournament-id)
        manager (or (is-eq caller contract-owner) (is-eq caller manager))
        (is-eq caller contract-owner)
    )
)
(define-public (create-tournament (name (string-ascii 50)) (entry-fee uint) (max-participants uint))
    (let (
        (tournament-id (+ (var-get tournament-counter) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set tournaments tournament-id {
        name: name,
        entry-fee: entry-fee,
        max-participants: max-participants,
        current-participants: u0,
        prize-pool: u0,
        sponsor-pool: u0,
        platform-fee: u0,
        first-place-bps: u6000,
        second-place-bps: u2500,
        third-place-bps: u1500,
        status: "registration",
        winner: none,
        second-place: none,
        third-place: none,
        prizes-distributed: false
    })
    (var-set tournament-counter tournament-id)
    (ok tournament-id)
    )
)

(define-public (create-tournament-custom (name (string-ascii 50)) (entry-fee uint) (max-participants uint) (first-bps uint) (second-bps uint) (third-bps uint))
    (let (
        (tournament-id (+ (var-get tournament-counter) u1))
        (total-bps (+ (+ first-bps second-bps) third-bps))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq total-bps u10000) err-invalid-distribution)
    (asserts! (>= first-bps second-bps) err-invalid-distribution)
    (asserts! (>= second-bps third-bps) err-invalid-distribution)
    
    (map-set tournaments tournament-id {
        name: name,
        entry-fee: entry-fee,
        max-participants: max-participants,
        current-participants: u0,
        prize-pool: u0,
        sponsor-pool: u0,
        platform-fee: u0,
        first-place-bps: first-bps,
        second-place-bps: second-bps,
        third-place-bps: third-bps,
        status: "registration",
        winner: none,
        second-place: none,
        third-place: none,
        prizes-distributed: false
    })
    (var-set tournament-counter tournament-id)
    (ok tournament-id)
    )
)

(define-public (join-tournament (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (current-participants (get current-participants tournament))
        (entry-fee (get entry-fee tournament))
        (participant-key { tournament-id: tournament-id, participant: tx-sender })
    )
    (asserts! (is-eq (get status tournament) "registration") err-tournament-active)
    (asserts! (not (is-eq (get status tournament) "cancelled")) err-tournament-cancelled)
    (asserts! (< current-participants (get max-participants tournament)) err-tournament-active)
    (asserts! (is-none (map-get? tournament-participants participant-key)) err-already-exists)
    
    (try! (stx-transfer? entry-fee tx-sender (as-contract tx-sender)))
    
    (let (
        (platform-fee-amount (/ (* entry-fee (var-get platform-fee-rate)) u10000))
        (prize-amount (- entry-fee platform-fee-amount))
    )
    
    (map-set tournament-participants participant-key {
        entry-paid: true,
        placement: u0
    })
    
    (map-set tournaments tournament-id (merge tournament {
        current-participants: (+ current-participants u1),
        prize-pool: (+ (get prize-pool tournament) prize-amount),
        platform-fee: (+ (get platform-fee tournament) platform-fee-amount)
    }))
    
    (var-set total-platform-revenue (+ (var-get total-platform-revenue) platform-fee-amount))
    )
    
    (let (
        (current-tournaments (default-to (list) (map-get? participant-tournaments tx-sender)))
    )
    (map-set participant-tournaments tx-sender (unwrap! (as-max-len? (append current-tournaments tournament-id) u100) err-insufficient-funds))
    )
    
    (ok true)
    )
)


(define-public (start-tournament (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
    )
    (asserts! (is-admin tournament-id tx-sender) err-owner-only)
    (asserts! (is-eq (get status tournament) "registration") err-tournament-active)
    (asserts! (not (is-eq (get status tournament) "cancelled")) err-tournament-cancelled)
    (asserts! (> (get current-participants tournament) u0) err-no-participants)
    
    (map-set tournaments tournament-id (merge tournament {
        status: "active"
    }))
    
    (ok true)
    )
)

(define-public (end-tournament (tournament-id uint) (winner principal) (second-place (optional principal)) (third-place (optional principal)))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (winner-key { tournament-id: tournament-id, participant: winner })
    )
    (asserts! (is-admin tournament-id tx-sender) err-owner-only)
    (asserts! (is-eq (get status tournament) "active") err-tournament-ended)
    (asserts! (is-some (map-get? tournament-participants winner-key)) err-invalid-participant)
    
    (map-set tournament-participants winner-key (merge (unwrap! (map-get? tournament-participants winner-key) err-not-found) {
        placement: u1
    }))
    
    (match second-place
        second-participant (let (
            (second-key { tournament-id: tournament-id, participant: second-participant })
        )
        (asserts! (is-some (map-get? tournament-participants second-key)) err-invalid-participant)
        (map-set tournament-participants second-key (merge (unwrap! (map-get? tournament-participants second-key) err-not-found) {
            placement: u2
        }))
        true
        )
        true
    )
    
    (match third-place
        third-participant (let (
            (third-key { tournament-id: tournament-id, participant: third-participant })
        )
        (asserts! (is-some (map-get? tournament-participants third-key)) err-invalid-participant)
        (map-set tournament-participants third-key (merge (unwrap! (map-get? tournament-participants third-key) err-not-found) {
            placement: u3
        }))
        true
        )
        true
    )
    
    (map-set tournaments tournament-id (merge tournament {
        status: "ended",
        winner: (some winner),
        second-place: second-place,
        third-place: third-place
    }))
    
    (ok true)
    )
)

(define-public (cancel-tournament (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (current-participants (get current-participants tournament))
        (entry-fee (get entry-fee tournament))
    )
    (asserts! (is-admin tournament-id tx-sender) err-owner-only)
    (asserts! (or (is-eq (get status tournament) "registration") (is-eq (get status tournament) "active")) err-tournament-ended)
    (asserts! (not (is-eq (get prizes-distributed tournament) true)) err-already-distributed)
    
    (map-set tournaments tournament-id (merge tournament {
        status: "cancelled"
    }))
    
    (ok true)
    )
)

(define-public (refund-participant (tournament-id uint) (participant principal))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (participant-key { tournament-id: tournament-id, participant: participant })
        (participant-info (unwrap! (map-get? tournament-participants participant-key) err-not-found))
        (entry-fee (get entry-fee tournament))
    )
    (asserts! (is-eq (get status tournament) "cancelled") err-tournament-active)
    (asserts! (is-eq (get entry-paid participant-info) true) err-invalid-participant)
    
    (try! (as-contract (stx-transfer? entry-fee tx-sender participant)))
    
    (map-delete tournament-participants participant-key)
    
    (ok true)
    )
)

(define-public (batch-refund-participants (tournament-id uint) (participants (list 50 principal)))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (entry-fee (get entry-fee tournament))
    )
    (asserts! (is-admin tournament-id tx-sender) err-owner-only)
    (asserts! (is-eq (get status tournament) "cancelled") err-tournament-active)
    
    (try! (fold refund-single-participant participants (ok tournament-id)))
    
    (ok true)
    )
)

(define-private (refund-single-participant (participant principal) (result (response uint uint)))
    (match result
        tournament-id (let (
            (participant-key { tournament-id: tournament-id, participant: participant })
            (participant-info (map-get? tournament-participants participant-key))
            (tournament (unwrap! (map-get? tournaments tournament-id) result))
            (entry-fee (get entry-fee tournament))
        )
        (match participant-info
            participant-data (begin
                (try! (as-contract (stx-transfer? entry-fee tx-sender participant)))
                (map-delete tournament-participants participant-key)
                (ok tournament-id)
            )
            (ok tournament-id)
        )
        )
        error-value (err error-value)
    )
)

(define-public (sponsor-tournament (tournament-id uint) (amount uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (sponsor-key { tournament-id: tournament-id, sponsor: tx-sender })
    )
    (asserts! (or (is-eq (get status tournament) "registration") (is-eq (get status tournament) "active")) err-tournament-ended)
    (asserts! (not (is-eq (get status tournament) "cancelled")) err-tournament-cancelled)
    (asserts! (> amount u0) err-insufficient-funds)
    (asserts! (is-none (map-get? tournament-sponsors sponsor-key)) err-sponsor-exists)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set tournament-sponsors sponsor-key {
        amount: amount,
        withdrawn: false
    })
    
    (map-set tournaments tournament-id (merge tournament {
        sponsor-pool: (+ (get sponsor-pool tournament) amount)
    }))
    
    (let (
        (current-sponsorships (default-to (list) (map-get? sponsor-tournaments tx-sender)))
    )
    (map-set sponsor-tournaments tx-sender (unwrap! (as-max-len? (append current-sponsorships tournament-id) u50) err-insufficient-funds))
    )
    
    (ok true)
    )
)

(define-public (withdraw-sponsorship (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (sponsor-key { tournament-id: tournament-id, sponsor: tx-sender })
        (sponsorship (unwrap! (map-get? tournament-sponsors sponsor-key) err-no-sponsorship))
        (amount (get amount sponsorship))
    )
    (asserts! (is-eq (get status tournament) "cancelled") err-tournament-active)
    (asserts! (not (get withdrawn sponsorship)) err-already-distributed)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    (map-set tournament-sponsors sponsor-key (merge sponsorship {
        withdrawn: true
    }))
    
    (map-set tournaments tournament-id (merge tournament {
        sponsor-pool: (- (get sponsor-pool tournament) amount)
    }))
    
    (ok true)
    )
)

(define-public (update-prize-distribution (tournament-id uint) (first-bps uint) (second-bps uint) (third-bps uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (total-bps (+ (+ first-bps second-bps) third-bps))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status tournament) "registration") err-tournament-active)
    (asserts! (is-eq total-bps u10000) err-invalid-distribution)
    (asserts! (>= first-bps second-bps) err-invalid-distribution)
    (asserts! (>= second-bps third-bps) err-invalid-distribution)
    
    (map-set tournaments tournament-id (merge tournament {
        first-place-bps: first-bps,
        second-place-bps: second-bps,
        third-place-bps: third-bps
    }))
    
    (ok true)
    )
)

(define-public (update-platform-fee-rate (new-rate uint))
    (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u2000) err-invalid-fee-rate)
    (var-set platform-fee-rate new-rate)
    (ok true)
    )
)

(define-public (withdraw-platform-revenue (amount uint))
    (let (
        (current-revenue (var-get total-platform-revenue))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount current-revenue) err-insufficient-revenue)
    
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    
    (var-set total-platform-revenue (- current-revenue amount))
    
    (ok true)
    )
)

(define-public (distribute-prizes (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (prize-pool (get prize-pool tournament))
        (sponsor-pool (get sponsor-pool tournament))
        (total-pool (+ prize-pool sponsor-pool))
        (winner (unwrap! (get winner tournament) err-not-found))
        (winner-prize (/ (* total-pool (get first-place-bps tournament)) u10000))
        (second-prize (/ (* total-pool (get second-place-bps tournament)) u10000))
        (third-prize (/ (* total-pool (get third-place-bps tournament)) u10000))
    )
    (asserts! (is-admin tournament-id tx-sender) err-owner-only)
    (asserts! (is-eq (get status tournament) "ended") err-tournament-active)
    (asserts! (is-eq (get prizes-distributed tournament) false) err-already-distributed)

    (try! (as-contract (stx-transfer? winner-prize tx-sender winner)))

    (match (get second-place tournament)
        second-participant (try! (as-contract (stx-transfer? second-prize tx-sender second-participant)))
        true
    )

    (match (get third-place tournament)
        third-participant (try! (as-contract (stx-transfer? third-prize tx-sender third-participant)))
        true
    )

    (map-set tournaments tournament-id (merge tournament {
        prizes-distributed: true
    }))

    (ok true)
    )
)


(define-read-only (get-tournament-manager (tournament-id uint))
    (map-get? tournament-manager tournament-id)
)

(define-public (set-tournament-manager (tournament-id uint) (manager principal))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status tournament) "registration") err-tournament-active)
    (map-set tournament-manager tournament-id manager)
    (ok true)
    )
)

(define-public (remove-tournament-manager (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status tournament) "registration") err-tournament-active)
    (map-delete tournament-manager tournament-id)
    (ok true)
    )
)


(define-read-only (get-tournament (tournament-id uint))
    (map-get? tournaments tournament-id)
)

(define-read-only (get-participant-info (tournament-id uint) (participant principal))
    (map-get? tournament-participants { tournament-id: tournament-id, participant: participant })
)

(define-read-only (get-participant-tournaments (participant principal))
    (map-get? participant-tournaments participant)
)

(define-read-only (get-tournament-count)
    (var-get tournament-counter)
)

(define-read-only (calculate-prizes (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (prize-pool (get prize-pool tournament))
        (sponsor-pool (get sponsor-pool tournament))
        (platform-fee (get platform-fee tournament))
        (total-pool (+ prize-pool sponsor-pool))
    )
    (ok {
        winner-prize: (/ (* total-pool (get first-place-bps tournament)) u10000),
        second-prize: (/ (* total-pool (get second-place-bps tournament)) u10000),
        third-prize: (/ (* total-pool (get third-place-bps tournament)) u10000),
        first-place-pct: (get first-place-bps tournament),
        second-place-pct: (get second-place-bps tournament),
        third-place-pct: (get third-place-bps tournament),
        entry-pool: prize-pool,
        sponsor-pool: sponsor-pool,
        platform-fee: platform-fee,
        total-pool: total-pool
    })
    )
)

(define-read-only (get-tournament-status (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
    )
    (ok {
        status: (get status tournament),
        can-be-cancelled: (and 
            (or (is-eq (get status tournament) "registration") (is-eq (get status tournament) "active"))
            (not (is-eq (get prizes-distributed tournament) true))
        ),
        participants-count: (get current-participants tournament),
        prize-pool: (get prize-pool tournament)
    })
    )
)

(define-read-only (get-sponsor-info (tournament-id uint) (sponsor principal))
    (map-get? tournament-sponsors { tournament-id: tournament-id, sponsor: sponsor })
)

(define-read-only (get-sponsor-tournaments (sponsor principal))
    (map-get? sponsor-tournaments sponsor)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

(define-read-only (get-total-platform-revenue)
    (var-get total-platform-revenue)
)

(define-read-only (calculate-entry-breakdown (entry-fee uint))
    (let (
        (platform-fee-amount (/ (* entry-fee (var-get platform-fee-rate)) u10000))
        (prize-amount (- entry-fee platform-fee-amount))
    )
    (ok {
        entry-fee: entry-fee,
        platform-fee: platform-fee-amount,
        prize-contribution: prize-amount,
        fee-rate-bps: (var-get platform-fee-rate)
    })
    )
)

(define-read-only (get-prize-distribution (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
    )
    (ok {
        first-place-bps: (get first-place-bps tournament),
        second-place-bps: (get second-place-bps tournament),
        third-place-bps: (get third-place-bps tournament),
        first-place-pct: (/ (get first-place-bps tournament) u100),
        second-place-pct: (/ (get second-place-bps tournament) u100),
        third-place-pct: (/ (get third-place-bps tournament) u100)
    })
    )
)
