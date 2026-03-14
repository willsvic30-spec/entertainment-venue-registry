;; title: entertainment_venue_registry
;; version: 1.0.0
;; summary: Smart contract for Entertainment Venue Registry

(define-constant contract-owner tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u422)

(define-data-var venue-counter uint u0)

(define-map venues
  { venue-id: uint }
  { name: (string-ascii 100),
    owner: principal,
    location: (string-ascii 200),
    capacity: uint,
    venue-type: (string-ascii 50),
    is-active: bool,
    created-at: uint,
    rating: uint })

(define-map venue-events
  { venue-id: uint, event-id: uint }
  { event-name: (string-ascii 100),
    event-date: uint,
    ticket-price: uint,
    available-tickets: uint })

(define-map owner-venues
  { owner: principal }
  { venue-ids: (list 100 uint) })

(define-read-only (get-venue (venue-id uint))
  (map-get? venues { venue-id: venue-id }))

(define-read-only (get-venue-event (venue-id uint) (event-id uint))
  (map-get? venue-events { venue-id: venue-id, event-id: event-id }))

(define-read-only (get-venue-count)
  (ok (var-get venue-counter)))

(define-public (register-venue (name (string-ascii 100)) (location (string-ascii 200)) (capacity uint) (venue-type (string-ascii 50)))
  (let ((new-id (+ (var-get venue-counter) u1)))
    (if (> capacity u0)
      (begin
        (map-set venues
          { venue-id: new-id }
          { name: name,
            owner: tx-sender,
            location: location,
            capacity: capacity,
            venue-type: venue-type,
            is-active: true,
            created-at: burn-block-height,
            rating: u0 })
        (var-set venue-counter new-id)
        (ok new-id))
      (err ERR-INVALID-INPUT))))

(define-public (update-venue-rating (venue-id uint) (new-rating uint))
  (let ((venue (map-get? venues { venue-id: venue-id })))
    (if (is-some venue)
      (if (<= new-rating u5)
        (let ((current-venue (unwrap! venue (err ERR-NOT-FOUND))))
          (map-set venues
            { venue-id: venue-id }
            (merge current-venue { rating: new-rating }))
          (ok true))
        (err ERR-INVALID-INPUT))
      (err ERR-NOT-FOUND))))

(define-public (deactivate-venue (venue-id uint))
  (let ((venue (map-get? venues { venue-id: venue-id })))
    (if (is-some venue)
      (let ((current-venue (unwrap! venue (err ERR-NOT-FOUND))))
        (if (is-eq (get owner current-venue) tx-sender)
          (begin
            (map-set venues
              { venue-id: venue-id }
              (merge current-venue { is-active: false }))
            (ok true))
          (err ERR-UNAUTHORIZED)))
      (err ERR-NOT-FOUND))))

(define-public (add-event (venue-id uint) (event-id uint) (event-name (string-ascii 100)) (event-date uint) (ticket-price uint) (available-tickets uint))
  (let ((venue (map-get? venues { venue-id: venue-id })))
    (if (is-some venue)
      (let ((current-venue (unwrap! venue (err ERR-NOT-FOUND))))
        (if (is-eq (get owner current-venue) tx-sender)
          (begin
            (map-set venue-events
              { venue-id: venue-id, event-id: event-id }
              { event-name: event-name,
                event-date: event-date,
                ticket-price: ticket-price,
                available-tickets: available-tickets })
            (ok true))
          (err ERR-UNAUTHORIZED)))
      (err ERR-NOT-FOUND))))

(define-public (purchase-event-ticket (venue-id uint) (event-id uint) (quantity uint))
  (let ((event (map-get? venue-events { venue-id: venue-id, event-id: event-id })))
    (if (is-some event)
      (let ((current-event (unwrap! event (err ERR-NOT-FOUND))))
        (if (>= (get available-tickets current-event) quantity)
          (begin
            (map-set venue-events
              { venue-id: venue-id, event-id: event-id }
              (merge current-event { available-tickets: (- (get available-tickets current-event) quantity) }))
            (ok true))
          (err ERR-INVALID-INPUT)))
      (err ERR-NOT-FOUND))))
