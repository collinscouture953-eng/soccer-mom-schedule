;; Digital Soccer Mom Schedule - Sports Team Transportation Coordination System
;; A Clarity smart contract for managing carpools, game schedules, and emergency contacts

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-already-assigned (err u104))
(define-constant err-capacity-exceeded (err u105))

;; Data Variables
(define-data-var next-event-id uint u1)
(define-data-var next-ride-id uint u1)
(define-data-var next-contact-id uint u1)

;; Data Maps
;; Sports events (games and practices)
(define-map events
    uint
    {
        event-type: (string-ascii 20),
        location: (string-ascii 100),
        date-time: (string-ascii 50),
        organizer: principal,
        created-at: uint
    }
)

;; Carpool ride assignments
(define-map rides
    uint
    {
        event-id: uint,
        driver: principal,
        departure-location: (string-ascii 100),
        departure-time: (string-ascii 20),
        capacity: uint,
        current-passengers: uint,
        notes: (string-ascii 200)
    }
)

;; Passenger assignments to rides
(define-map passenger-assignments
    { ride-id: uint, passenger: principal }
    {
        assigned-at: uint,
        pickup-location: (string-ascii 100)
    }
)

;; Emergency contacts
(define-map emergency-contacts
    uint
    {
        player-name: (string-ascii 50),
        contact-person: (string-ascii 50),
        phone-number: (string-ascii 20),
        relationship: (string-ascii 30),
        added-by: principal
    }
)

;; Equipment sharing tracker
(define-map equipment-sharing
    { owner: principal, item-name: (string-ascii 50) }
    {
        item-description: (string-ascii 100),
        available: bool,
        borrower: (optional principal),
        borrowed-at: (optional uint)
    }
)

;; Public Functions

;; Create a new sports event
(define-public (create-event (event-type (string-ascii 20)) (location (string-ascii 100)) (date-time (string-ascii 50)))
    (let
        (
            (event-id (var-get next-event-id))
        )
        (map-set events event-id
            {
                event-type: event-type,
                location: location,
                date-time: date-time,
                organizer: tx-sender,
                created-at: stacks-block-height
            }
        )
        (var-set next-event-id (+ event-id u1))
        (ok event-id)
    )
)

;; Create a carpool ride for an event
(define-public (create-ride (event-id uint) (departure-location (string-ascii 100)) (departure-time (string-ascii 20)) (capacity uint) (notes (string-ascii 200)))
    (let
        (
            (ride-id (var-get next-ride-id))
        )
        (asserts! (is-some (map-get? events event-id)) err-not-found)
        (asserts! (> capacity u0) err-invalid-input)
        (map-set rides ride-id
            {
                event-id: event-id,
                driver: tx-sender,
                departure-location: departure-location,
                departure-time: departure-time,
                capacity: capacity,
                current-passengers: u0,
                notes: notes
            }
        )
        (var-set next-ride-id (+ ride-id u1))
        (ok ride-id)
    )
)

;; Assign passenger to a ride
(define-public (assign-passenger (ride-id uint) (passenger principal) (pickup-location (string-ascii 100)))
    (let
        (
            (ride-info (unwrap! (map-get? rides ride-id) err-not-found))
            (current-count (get current-passengers ride-info))
        )
        (asserts! (is-none (map-get? passenger-assignments { ride-id: ride-id, passenger: passenger })) err-already-assigned)
        (asserts! (< current-count (get capacity ride-info)) err-capacity-exceeded)
        
        (map-set passenger-assignments
            { ride-id: ride-id, passenger: passenger }
            {
                assigned-at: stacks-block-height,
                pickup-location: pickup-location
            }
        )
        
        (map-set rides ride-id
            (merge ride-info { current-passengers: (+ current-count u1) })
        )
        
        (ok true)
    )
)

;; Remove passenger from ride
(define-public (remove-passenger (ride-id uint) (passenger principal))
    (let
        (
            (ride-info (unwrap! (map-get? rides ride-id) err-not-found))
            (assignment (unwrap! (map-get? passenger-assignments { ride-id: ride-id, passenger: passenger }) err-not-found))
        )
        (asserts! (or (is-eq tx-sender passenger) (is-eq tx-sender (get driver ride-info))) err-unauthorized)
        
        (map-delete passenger-assignments { ride-id: ride-id, passenger: passenger })
        
        (map-set rides ride-id
            (merge ride-info { current-passengers: (- (get current-passengers ride-info) u1) })
        )
        
        (ok true)
    )
)

;; Add emergency contact
(define-public (add-emergency-contact (player-name (string-ascii 50)) (contact-person (string-ascii 50)) (phone-number (string-ascii 20)) (relationship (string-ascii 30)))
    (let
        (
            (contact-id (var-get next-contact-id))
        )
        (map-set emergency-contacts contact-id
            {
                player-name: player-name,
                contact-person: contact-person,
                phone-number: phone-number,
                relationship: relationship,
                added-by: tx-sender
            }
        )
        (var-set next-contact-id (+ contact-id u1))
        (ok contact-id)
    )
)

;; Share equipment
(define-public (share-equipment (item-name (string-ascii 50)) (item-description (string-ascii 100)))
    (let
        (
            (key { owner: tx-sender, item-name: item-name })
        )
        (map-set equipment-sharing key
            {
                item-description: item-description,
                available: true,
                borrower: none,
                borrowed-at: none
            }
        )
        (ok true)
    )
)

;; Borrow equipment
(define-public (borrow-equipment (owner principal) (item-name (string-ascii 50)))
    (let
        (
            (key { owner: owner, item-name: item-name })
            (equipment-info (unwrap! (map-get? equipment-sharing key) err-not-found))
        )
        (asserts! (get available equipment-info) err-unauthorized)
        
        (map-set equipment-sharing key
            (merge equipment-info 
                {
                    available: false,
                    borrower: (some tx-sender),
                    borrowed-at: (some stacks-block-height)
                }
            )
        )
        
        (ok true)
    )
)

;; Return equipment
(define-public (return-equipment (owner principal) (item-name (string-ascii 50)))
    (let
        (
            (key { owner: owner, item-name: item-name })
            (equipment-info (unwrap! (map-get? equipment-sharing key) err-not-found))
        )
        (asserts! (is-eq (some tx-sender) (get borrower equipment-info)) err-unauthorized)
        
        (map-set equipment-sharing key
            (merge equipment-info 
                {
                    available: true,
                    borrower: none,
                    borrowed-at: none
                }
            )
        )
        
        (ok true)
    )
)

;; Read-only Functions

;; Get event details
(define-read-only (get-event (event-id uint))
    (map-get? events event-id)
)

;; Get ride details
(define-read-only (get-ride (ride-id uint))
    (map-get? rides ride-id)
)

;; Get passenger assignment
(define-read-only (get-passenger-assignment (ride-id uint) (passenger principal))
    (map-get? passenger-assignments { ride-id: ride-id, passenger: passenger })
)

;; Get emergency contact
(define-read-only (get-emergency-contact (contact-id uint))
    (map-get? emergency-contacts contact-id)
)

;; Get equipment info
(define-read-only (get-equipment-info (owner principal) (item-name (string-ascii 50)))
    (map-get? equipment-sharing { owner: owner, item-name: item-name })
)

;; Get next IDs (for reference)
(define-read-only (get-next-event-id)
    (var-get next-event-id)
)

(define-read-only (get-next-ride-id)
    (var-get next-ride-id)
)

(define-read-only (get-next-contact-id)
    (var-get next-contact-id)
)


