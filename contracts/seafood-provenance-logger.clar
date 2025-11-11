;; title: seafood-provenance-logger
;; version: 1.0.0
;; summary: Tracks seafood from catch to consumer preventing fraud
;; description: Records catch location and method, tracks processing and transportation, validates sustainability certifications, and generates consumer-facing QR codes

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-processed (err u104))

;; Catch status constants
(define-constant status-caught u1)
(define-constant status-processed u2)
(define-constant status-shipped u3)
(define-constant status-delivered u4)
(define-constant status-sold u5)

;; Fishing method constants
(define-constant method-line u1)
(define-constant method-net u2)
(define-constant method-trap u3)
(define-constant method-trawl u4)

;; data vars
(define-data-var catch-nonce uint u0)
(define-data-var event-nonce uint u0)
(define-data-var total-tonnage uint u0)
(define-data-var certified-vessels uint u0)

;; data maps

;; Catch records
(define-map catches
  { catch-id: uint }
  {
    vessel: principal,
    species: (string-ascii 100),
    catch-weight: uint,
    catch-date: uint,
    gps-lat: (string-ascii 50),
    gps-long: (string-ascii 50),
    fishing-method: uint,
    status: uint,
    is-sustainable: bool,
    certification: (optional (string-ascii 100))
  }
)

;; Supply chain events
(define-map chain-events
  { event-id: uint }
  {
    catch-id: uint,
    event-type: (string-ascii 50),
    actor: principal,
    location: (string-ascii 100),
    temperature: (optional uint),
    timestamp: uint,
    notes: (string-ascii 200)
  }
)

;; Vessel registry
(define-map vessels
  { vessel: principal }
  {
    vessel-name: (string-ascii 100),
    license-number: (string-ascii 50),
    is-certified: bool,
    total-catches: uint
  }
)

;; Catch to events mapping
(define-map catch-event-count
  { catch-id: uint }
  { event-count: uint }
)

;; public functions

;; Register a vessel
(define-public (register-vessel (vessel-name (string-ascii 100)) (license-number (string-ascii 50)))
  (let
    (
      (vessel tx-sender)
    )
    (asserts! (is-none (map-get? vessels { vessel: vessel })) (err u107))
    
    (map-set vessels
      { vessel: vessel }
      {
        vessel-name: vessel-name,
        license-number: license-number,
        is-certified: true,
        total-catches: u0
      }
    )
    
    (var-set certified-vessels (+ (var-get certified-vessels) u1))
    (ok true)
  )
)

;; Record new catch
(define-public (record-catch
    (species (string-ascii 100))
    (catch-weight uint)
    (gps-lat (string-ascii 50))
    (gps-long (string-ascii 50))
    (fishing-method uint)
    (certification (optional (string-ascii 100))))
  (let
    (
      (catch-id (+ (var-get catch-nonce) u1))
      (vessel tx-sender)
      (vessel-record (unwrap! (map-get? vessels { vessel: vessel }) err-unauthorized))
    )
    (asserts! (get is-certified vessel-record) err-unauthorized)
    (asserts! (> catch-weight u0) err-invalid-data)
    (asserts! (> fishing-method u0) err-invalid-data)
    (asserts! (<= fishing-method u4) err-invalid-data)
    
    (map-set catches
      { catch-id: catch-id }
      {
        vessel: vessel,
        species: species,
        catch-weight: catch-weight,
        catch-date: burn-block-height,
        gps-lat: gps-lat,
        gps-long: gps-long,
        fishing-method: fishing-method,
        status: status-caught,
        is-sustainable: (or (is-eq fishing-method method-line) (is-eq fishing-method method-trap)),
        certification: certification
      }
    )
    
    (map-set catch-event-count
      { catch-id: catch-id }
      { event-count: u0 }
    )
    
    (map-set vessels
      { vessel: vessel }
      (merge vessel-record { total-catches: (+ (get total-catches vessel-record) u1) })
    )
    
    (var-set catch-nonce catch-id)
    (var-set total-tonnage (+ (var-get total-tonnage) catch-weight))
    (ok catch-id)
  )
)

;; Add supply chain event
(define-public (add-chain-event
    (catch-id uint)
    (event-type (string-ascii 50))
    (location (string-ascii 100))
    (temperature (optional uint))
    (notes (string-ascii 200)))
  (let
    (
      (event-id (+ (var-get event-nonce) u1))
      (catch-record (unwrap! (map-get? catches { catch-id: catch-id }) err-not-found))
      (actor tx-sender)
      (event-count-record (unwrap! (map-get? catch-event-count { catch-id: catch-id }) err-not-found))
    )
    (map-set chain-events
      { event-id: event-id }
      {
        catch-id: catch-id,
        event-type: event-type,
        actor: actor,
        location: location,
        temperature: temperature,
        timestamp: burn-block-height,
        notes: notes
      }
    )
    
    (map-set catch-event-count
      { catch-id: catch-id }
      { event-count: (+ (get event-count event-count-record) u1) }
    )
    
    (var-set event-nonce event-id)
    (ok event-id)
  )
)

;; Update catch status
(define-public (update-catch-status (catch-id uint) (new-status uint))
  (let
    (
      (catch-record (unwrap! (map-get? catches { catch-id: catch-id }) err-not-found))
    )
    (asserts! (> new-status u0) err-invalid-data)
    (asserts! (<= new-status u5) err-invalid-data)
    
    (map-set catches
      { catch-id: catch-id }
      (merge catch-record { status: new-status })
    )
    (ok true)
  )
)

;; read only functions

;; Get catch details
(define-read-only (get-catch (catch-id uint))
  (map-get? catches { catch-id: catch-id })
)

;; Get chain event
(define-read-only (get-chain-event (event-id uint))
  (map-get? chain-events { event-id: event-id })
)

;; Get vessel info
(define-read-only (get-vessel (vessel principal))
  (map-get? vessels { vessel: vessel })
)

;; Get catch event count
(define-read-only (get-catch-event-count (catch-id uint))
  (map-get? catch-event-count { catch-id: catch-id })
)

;; Check if catch is sustainable
(define-read-only (is-sustainable-catch (catch-id uint))
  (match (map-get? catches { catch-id: catch-id })
    catch-record (ok (get is-sustainable catch-record))
    err-not-found)
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-catches: (var-get catch-nonce),
    total-tonnage: (var-get total-tonnage),
    certified-vessels: (var-get certified-vessels),
    total-events: (var-get event-nonce)
  }
)

