;; title: school_bus_route_registry
;; version: 1.0.0
;; summary: Smart contract for School Bus Route Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-route-id uint u1)

(define-map routes
  { route-id: uint }
  { route-number: (string-ascii 10),
    school-name: (string-ascii 50),
    start-stop: (string-ascii 100),
    end-stop: (string-ascii 100),
    driver-principal: principal,
    capacity: uint,
    active: bool,
    created-at: uint })

(define-map drivers
  { driver-principal: principal }
  { driver-name: (string-ascii 50),
    license-number: (string-ascii 20),
    verified: bool,
    registered-at: uint })

(define-map route-assignments
  { assignment-id: uint }
  { route-id: uint,
    driver-principal: principal,
    assigned-at: uint })

(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id }))

(define-read-only (get-driver-info (driver-principal principal))
  (map-get? drivers { driver-principal: driver-principal }))

(define-read-only (get-total-routes)
  (- (var-get next-route-id) u1))

(define-public (register-driver (driver-name (string-ascii 50)) (license-number (string-ascii 20)))
  (begin
    (asserts! (> (len driver-name) u0) (err ERR-INVALID-INPUT))
    (asserts! (> (len license-number) u0) (err ERR-INVALID-INPUT))
    (asserts! (is-none (map-get? drivers { driver-principal: tx-sender })) (err ERR-ALREADY-EXISTS))
    (map-set drivers
      { driver-principal: tx-sender }
      { driver-name: driver-name,
        license-number: license-number,
        verified: false,
        registered-at: burn-block-height })
    (ok true)))

(define-public (verify-driver (driver-principal principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (let ((driver-data (map-get? drivers { driver-principal: driver-principal })))
      (asserts! (is-some driver-data) (err ERR-NOT-FOUND))
      (map-set drivers
        { driver-principal: driver-principal }
        (merge (unwrap-panic driver-data) { verified: true }))
      (ok true))))

(define-public (create-route (route-number (string-ascii 10)) (school-name (string-ascii 50)) (start-stop (string-ascii 100)) (end-stop (string-ascii 100)) (capacity uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (> (len route-number) u0) (err ERR-INVALID-INPUT))
    (asserts! (> capacity u0) (err ERR-INVALID-INPUT))
    (let ((route-id (var-get next-route-id)))
      (map-set routes
        { route-id: route-id }
        { route-number: route-number,
          school-name: school-name,
          start-stop: start-stop,
          end-stop: end-stop,
          driver-principal: tx-sender,
          capacity: capacity,
          active: true,
          created-at: burn-block-height })
      (var-set next-route-id (+ route-id u1))
      (ok route-id))))

(define-public (assign-driver-to-route (route-id uint) (driver-principal principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some (map-get? routes { route-id: route-id })) (err ERR-NOT-FOUND))
    (asserts! (is-some (map-get? drivers { driver-principal: driver-principal })) (err ERR-NOT-FOUND))
    (let ((driver-data (unwrap-panic (map-get? drivers { driver-principal: driver-principal }))))
      (asserts! (get verified driver-data) (err ERR-UNAUTHORIZED))
      (map-set routes
        { route-id: route-id }
        (merge (unwrap-panic (map-get? routes { route-id: route-id })) { driver-principal: driver-principal }))
      (ok true))))

(define-public (deactivate-route (route-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some (map-get? routes { route-id: route-id })) (err ERR-NOT-FOUND))
    (map-set routes
      { route-id: route-id }
      (merge (unwrap-panic (map-get? routes { route-id: route-id })) { active: false }))
    (ok true)))
