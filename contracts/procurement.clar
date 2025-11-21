
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u1)
(define-constant ERR-NOT-FOUND u2)
(define-constant ERR-INVALID-STATUS u3)

(define-map bids
  {bid-id: uint}
  {vendor: principal, amount: uint, status: (string-ascii 20), description: (string-ascii 200)})

(define-map vendors
  {vendor: principal}
  {name: (string-ascii 100), rating: uint, total-contracts: uint})

(define-map contracts
  {contract-id: uint}
  {vendor: principal, value: uint, completion-percent: uint, status: (string-ascii 20)})

(define-map compliance-records
  {record-id: uint}
  {vendor: principal, check-date: uint, status: (string-ascii 20)})

(define-data-var bid-counter uint u0)
(define-data-var contract-counter uint u0)
(define-data-var compliance-counter uint u0)

(define-public (submit-bid (amount uint) (description (string-ascii 200)))
  (let ((bid-id (+ (var-get bid-counter) u1)))
    (begin
      (map-set bids
        {bid-id: bid-id}
        {vendor: tx-sender, amount: amount, status: "submitted", description: description})
      (var-set bid-counter bid-id)
      (ok bid-id))))

(define-public (register-vendor (name (string-ascii 100)))
  (begin
    (map-set vendors
      {vendor: tx-sender}
      {name: name, rating: u0, total-contracts: u0})
    (ok true)))

(define-public (award-contract (bid-id uint) (contract-value uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (let ((bid (map-get? bids {bid-id: bid-id})))
      (match bid
        current-bid
          (let ((contract-id (+ (var-get contract-counter) u1)))
            (begin
              (map-set contracts
                {contract-id: contract-id}
                {vendor: (get vendor current-bid), value: contract-value, completion-percent: u0, status: "awarded"})
              (var-set contract-counter contract-id)
              (ok contract-id)))
        (err ERR-NOT-FOUND)))
    (err ERR-UNAUTHORIZED)))

(define-public (update-contract-progress (contract-id uint) (percent uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (let ((contract (map-get? contracts {contract-id: contract-id})))
      (match contract
        current-contract
          (begin
            (map-set contracts
              {contract-id: contract-id}
              {vendor: (get vendor current-contract),
               value: (get value current-contract),
               completion-percent: percent,
               status: (if (is-eq percent u100) "completed" "in-progress")})
            (ok true))
        (err ERR-NOT-FOUND)))
    (err ERR-UNAUTHORIZED)))

(define-public (log-compliance-check (vendor principal))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (let ((record-id (+ (var-get compliance-counter) u1)))
      (begin
        (map-set compliance-records
          {record-id: record-id}
          {vendor: vendor, check-date: u0, status: "passed"})
        (var-set compliance-counter record-id)
        (ok record-id)))
    (err ERR-UNAUTHORIZED)))

(define-public (evaluate-vendor (vendor principal) (rating uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (let ((vendor-info (map-get? vendors {vendor: vendor})))
      (match vendor-info
        current-vendor
          (begin
            (map-set vendors
              {vendor: vendor}
              {name: (get name current-vendor),
               rating: rating,
               total-contracts: (get total-contracts current-vendor)})
            (ok true))
        (err ERR-NOT-FOUND)))
    (err ERR-UNAUTHORIZED)))

(define-read-only (get-bid (bid-id uint))
  (map-get? bids {bid-id: bid-id}))

(define-read-only (get-vendor-info (vendor principal))
  (map-get? vendors {vendor: vendor}))

(define-read-only (get-contract (contract-id uint))
  (map-get? contracts {contract-id: contract-id}))

(define-read-only (get-compliance-record (record-id uint))
  (map-get? compliance-records {record-id: record-id}))

(define-read-only (get-bid-count)
  (var-get bid-counter))

(define-read-only (get-contract-count)
  (var-get contract-counter))

(define-read-only (get-compliance-count)
  (var-get compliance-counter))

