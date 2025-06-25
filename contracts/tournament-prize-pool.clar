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

(define-data-var tournament-counter uint u0)

(define-map tournaments uint {
    name: (string-ascii 50),
    entry-fee: uint,
    max-participants: uint,
    current-participants: uint,
    prize-pool: uint,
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
    (asserts! (< current-participants (get max-participants tournament)) err-tournament-active)
    (asserts! (is-none (map-get? tournament-participants participant-key)) err-already-exists)
    
    (try! (stx-transfer? entry-fee tx-sender (as-contract tx-sender)))
    
    (map-set tournament-participants participant-key {
        entry-paid: true,
        placement: u0
    })
    
    (map-set tournaments tournament-id (merge tournament {
        current-participants: (+ current-participants u1),
        prize-pool: (+ (get prize-pool tournament) entry-fee)
    }))
    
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
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status tournament) "registration") err-tournament-active)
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
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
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

(define-public (distribute-prizes (tournament-id uint))
    (let (
        (tournament (unwrap! (map-get? tournaments tournament-id) err-not-found))
        (prize-pool (get prize-pool tournament))
        (winner (unwrap! (get winner tournament) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status tournament) "ended") err-tournament-active)
    (asserts! (is-eq (get prizes-distributed tournament) false) err-already-distributed)
    
    (let (
        (winner-prize (/ (* prize-pool u60) u100))
        (second-prize (/ (* prize-pool u25) u100))
        (third-prize (/ (* prize-pool u15) u100))
    )
    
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
    )
    (ok {
        winner-prize: (/ (* prize-pool u60) u100),
        second-prize: (/ (* prize-pool u25) u100),
        third-prize: (/ (* prize-pool u15) u100),
        total-pool: prize-pool
    })
    )
)