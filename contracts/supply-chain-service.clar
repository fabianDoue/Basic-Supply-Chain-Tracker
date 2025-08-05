;; Supply Chain Tracker Contract
;; A comprehensive system for tracking products through the supply chain
;; with quality checks and supplier verification

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ITEM_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_SUPPLIER_NOT_VERIFIED (err u103))
(define-constant ERR_INVALID_QUALITY_SCORE (err u104))
(define-constant ERR_ITEM_ALREADY_EXISTS (err u105))
(define-constant ERR_INVALID_SUPPLIER (err u106))

;; Status constants
(define-constant STATUS_CREATED u0)
(define-constant STATUS_IN_PRODUCTION u1)
(define-constant STATUS_QUALITY_CHECK u2)
(define-constant STATUS_APPROVED u3)
(define-constant STATUS_SHIPPED u4)
(define-constant STATUS_DELIVERED u5)
(define-constant STATUS_REJECTED u6)

;; Data Variables
(define-data-var next-item-id uint u1)

;; Data Maps
(define-map suppliers
    principal
    {
        name: (string-ascii 50),
        verified: bool,
        verification-date: uint,
        reputation-score: uint
    }
)

(define-map items
    uint
    {
        name: (string-ascii 100),
        description: (string-ascii 500),
        supplier: principal,
        owner: principal,
        status: uint,
        quality-score: uint,
        created-at: uint,
        updated-at: uint
    }
)

(define-map item-history
    { item-id: uint, sequence: uint }
    {
        status: uint,
        quality-score: uint,
        updated-by: principal,
        timestamp: uint,
        notes: (string-ascii 200)
    }
)

(define-map item-sequence uint uint)

;; Authorization Maps
(define-map authorized-operators principal bool)
(define-map quality-inspectors principal bool)

;; Public Functions

;; Register a new supplier
(define-public (register-supplier (supplier principal) (name (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (ok (map-set suppliers supplier {
            name: name,
            verified: false,
            verification-date: u0,
            reputation-score: u50
        }))
    )
)

;; Verify a supplier
(define-public (verify-supplier (supplier principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (match (map-get? suppliers supplier)
            supplier-data (ok (map-set suppliers supplier
                (merge supplier-data {
                    verified: true,
                    verification-date: stacks-block-height
                })))
            ERR_INVALID_SUPPLIER
        )
    )
)

;; Add authorized operator
(define-public (add-operator (operator principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (ok (map-set authorized-operators operator true))
    )
)

;; Add quality inspector
(define-public (add-quality-inspector (inspector principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (ok (map-set quality-inspectors inspector true))
    )
)

;; Register a new item
(define-public (register-item
    (name (string-ascii 100))
    (description (string-ascii 500))
    (supplier principal))
    (let
        (
            (item-id (var-get next-item-id))
            (supplier-data (unwrap! (map-get? suppliers supplier) ERR_INVALID_SUPPLIER))
        )
        (asserts! (get verified supplier-data) ERR_SUPPLIER_NOT_VERIFIED)
        (asserts! (is-none (map-get? items item-id)) ERR_ITEM_ALREADY_EXISTS)

        ;; Create the item
        (map-set items item-id {
            name: name,
            description: description,
            supplier: supplier,
            owner: tx-sender,
            status: STATUS_CREATED,
            quality-score: u0,
            created-at: stacks-block-height,
            updated-at: stacks-block-height
        })

        ;; Initialize sequence counter
        (map-set item-sequence item-id u0)

        ;; Add initial history entry
        (map-set item-history
            { item-id: item-id, sequence: u0 }
            {
                status: STATUS_CREATED,
                quality-score: u0,
                updated-by: tx-sender,
                timestamp: stacks-block-height,
                notes: "Item registered"
            }
        )

        ;; Increment next item ID
        (var-set next-item-id (+ item-id u1))

        (ok item-id)
    )
)

;; Update item status
(define-public (update-status (item-id uint) (new-status uint) (notes (string-ascii 200)))
    (let
        (
            (item (unwrap! (map-get? items item-id) ERR_ITEM_NOT_FOUND))
            (current-sequence (default-to u0 (map-get? item-sequence item-id)))
            (new-sequence (+ current-sequence u1))
        )
        (asserts! (or
            (is-eq tx-sender (get owner item))
            (is-eq tx-sender (get supplier item))
            (default-to false (map-get? authorized-operators tx-sender))
        ) ERR_UNAUTHORIZED)

        (asserts! (<= new-status STATUS_REJECTED) ERR_INVALID_STATUS)

        ;; Update item
        (map-set items item-id
            (merge item {
                status: new-status,
                updated-at: stacks-block-height
            }))

        ;; Add history entry
        (map-set item-history
            { item-id: item-id, sequence: new-sequence }
            {
                status: new-status,
                quality-score: (get quality-score item),
                updated-by: tx-sender,
                timestamp: stacks-block-height,
                notes: notes
            }
        )

        ;; Update sequence
        (map-set item-sequence item-id new-sequence)

        (ok true)
    )
)

;; Perform quality check
(define-public (quality-check (item-id uint) (quality-score uint) (notes (string-ascii 200)))
    (let
        (
            (item (unwrap! (map-get? items item-id) ERR_ITEM_NOT_FOUND))
            (current-sequence (default-to u0 (map-get? item-sequence item-id)))
            (new-sequence (+ current-sequence u1))
            (new-status (if (>= quality-score u70) STATUS_APPROVED STATUS_REJECTED))
        )
        (asserts! (default-to false (map-get? quality-inspectors tx-sender)) ERR_UNAUTHORIZED)
        (asserts! (<= quality-score u100) ERR_INVALID_QUALITY_SCORE)

        ;; Update item with quality score and new status
        (map-set items item-id
            (merge item {
                quality-score: quality-score,
                status: new-status,
                updated-at: stacks-block-height
            }))

        ;; Add history entry
        (map-set item-history
            { item-id: item-id, sequence: new-sequence }
            {
                status: new-status,
                quality-score: quality-score,
                updated-by: tx-sender,
                timestamp: stacks-block-height,
                notes: notes
            }
        )

        ;; Update sequence
        (map-set item-sequence item-id new-sequence)

        (ok new-status)
    )
)

;; Transfer item ownership
(define-public (transfer-ownership (item-id uint) (new-owner principal))
    (let
        (
            (item (unwrap! (map-get? items item-id) ERR_ITEM_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender (get owner item)) ERR_UNAUTHORIZED)

        (map-set items item-id
            (merge item {
                owner: new-owner,
                updated-at: stacks-block-height
            }))

        (ok true)
    )
)

;; Read-only functions

;; Get item details
(define-read-only (get-item (item-id uint))
    (map-get? items item-id)
)

;; Get supplier details
(define-read-only (get-supplier (supplier principal))
    (map-get? suppliers supplier)
)

;; Get item history entry
(define-read-only (get-item-history (item-id uint) (sequence uint))
    (map-get? item-history { item-id: item-id, sequence: sequence })
)

;; Get current sequence for an item
(define-read-only (get-item-sequence (item-id uint))
    (default-to u0 (map-get? item-sequence item-id))
)

;; Check if address is authorized operator
(define-read-only (is-authorized-operator (operator principal))
    (default-to false (map-get? authorized-operators operator))
)

;; Check if address is quality inspector
(define-read-only (is-quality-inspector (inspector principal))
    (default-to false (map-get? quality-inspectors inspector))
)

;; Get status name (helper function)
(define-read-only (get-status-name (status uint))
    (if (is-eq status STATUS_CREATED) "Created"
    (if (is-eq status STATUS_IN_PRODUCTION) "In Production"
    (if (is-eq status STATUS_QUALITY_CHECK) "Quality Check"
    (if (is-eq status STATUS_APPROVED) "Approved"
    (if (is-eq status STATUS_SHIPPED) "Shipped"
    (if (is-eq status STATUS_DELIVERED) "Delivered"
    (if (is-eq status STATUS_REJECTED) "Rejected"
    "Unknown")))))))
)

;; Get next available item ID
(define-read-only (get-next-item-id)
    (var-get next-item-id)
)

;; Get contract owner
(define-read-only (get-contract-owner)
    CONTRACT_OWNER
)
