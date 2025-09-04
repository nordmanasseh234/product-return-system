;; Product Return Processing System
;; Automated return system with condition verification, refund processing, and inventory management

;; Constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_PRODUCT (err u101))
(define-constant ERR_RETURN_NOT_FOUND (err u102))
(define-constant ERR_INVALID_CONDITION (err u103))
(define-constant ERR_REFUND_FAILED (err u104))
(define-constant ERR_PRODUCT_NOT_FOUND (err u105))
(define-constant ERR_RETURN_EXPIRED (err u106))
(define-constant ERR_RETURN_ALREADY_PROCESSED (err u107))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant RETURN_WINDOW u30) ;; 30 days return window
(define-constant CONDITION_EXCELLENT u5)
(define-constant CONDITION_GOOD u4)
(define-constant CONDITION_FAIR u3)
(define-constant CONDITION_POOR u2)
(define-constant CONDITION_DAMAGED u1)

;; Data maps and variables
(define-map products
    { product-id: uint }
    {
        name: (string-ascii 64),
        price: uint,
        inventory: uint,
        returnable: bool,
        owner: principal
    }
)

(define-map returns
    { return-id: uint }
    {
        product-id: uint,
        customer: principal,
        condition: uint,
        reason: (string-ascii 128),
        requested-at: uint,
        processed: bool,
        refund-amount: uint,
        status: (string-ascii 20)
    }
)

(define-data-var next-product-id uint u1)
(define-data-var next-return-id uint u1)
(define-data-var total-refunds uint u0)

;; Private functions
(define-private (calculate-refund-amount (price uint) (condition uint))
    (if (is-eq condition CONDITION_EXCELLENT)
        price
        (if (is-eq condition CONDITION_GOOD)
            (/ (* price u90) u100) ;; 90% refund
            (if (is-eq condition CONDITION_FAIR)
                (/ (* price u75) u100) ;; 75% refund
                (if (is-eq condition CONDITION_POOR)
                    (/ (* price u50) u100) ;; 50% refund
                    (/ (* price u25) u100) ;; 25% refund for damaged
                )
            )
        )
    )
)

(define-private (is-return-window-valid (requested-at uint))
    (<= requested-at (+ stacks-block-height RETURN_WINDOW))
)

(define-private (is-valid-condition (condition uint))
    (and (>= condition CONDITION_DAMAGED) (<= condition CONDITION_EXCELLENT))
)

;; Public functions
(define-public (add-product (name (string-ascii 64)) (price uint) (inventory uint) (returnable bool))
    (let ((product-id (var-get next-product-id)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (> price u0) ERR_INVALID_PRODUCT)
        (map-set products
            { product-id: product-id }
            {
                name: name,
                price: price,
                inventory: inventory,
                returnable: returnable,
                owner: tx-sender
            }
        )
        (var-set next-product-id (+ product-id u1))
        (ok product-id)
    )
)

(define-public (initiate-return (product-id uint) (condition uint) (reason (string-ascii 128)))
    (let (
        (product (unwrap! (map-get? products { product-id: product-id }) ERR_PRODUCT_NOT_FOUND))
        (return-id (var-get next-return-id))
        (refund-amount (calculate-refund-amount (get price product) condition))
    )
        (asserts! (get returnable product) ERR_INVALID_PRODUCT)
        (asserts! (is-valid-condition condition) ERR_INVALID_CONDITION)
        (map-set returns
            { return-id: return-id }
            {
                product-id: product-id,
                customer: tx-sender,
                condition: condition,
                reason: reason,
                requested-at: stacks-block-height,
                processed: false,
                refund-amount: refund-amount,
                status: "pending"
            }
        )
        (var-set next-return-id (+ return-id u1))
        (ok return-id)
    )
)

(define-public (process-return (return-id uint))
    (let (
        (return-request (unwrap! (map-get? returns { return-id: return-id }) ERR_RETURN_NOT_FOUND))
        (product (unwrap! (map-get? products { product-id: (get product-id return-request) }) ERR_PRODUCT_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (not (get processed return-request)) ERR_RETURN_ALREADY_PROCESSED)
        (asserts! (is-return-window-valid (get requested-at return-request)) ERR_RETURN_EXPIRED)
        
        ;; Update return status
        (map-set returns
            { return-id: return-id }
            (merge return-request {
                processed: true,
                status: "approved"
            })
        )
        
        ;; Update inventory
        (map-set products
            { product-id: (get product-id return-request) }
            (merge product {
                inventory: (+ (get inventory product) u1)
            })
        )
        
        ;; Update total refunds
        (var-set total-refunds (+ (var-get total-refunds) (get refund-amount return-request)))
        
        (ok (get refund-amount return-request))
    )
)

(define-public (reject-return (return-id uint))
    (let ((return-request (unwrap! (map-get? returns { return-id: return-id }) ERR_RETURN_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (not (get processed return-request)) ERR_RETURN_ALREADY_PROCESSED)
        
        (map-set returns
            { return-id: return-id }
            (merge return-request {
                processed: true,
                status: "rejected"
            })
        )
        (ok true)
    )
)

(define-public (update-inventory (product-id uint) (new-inventory uint))
    (let ((product (unwrap! (map-get? products { product-id: product-id }) ERR_PRODUCT_NOT_FOUND)))
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (map-set products
            { product-id: product-id }
            (merge product { inventory: new-inventory })
        )
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-product (product-id uint))
    (map-get? products { product-id: product-id })
)

(define-read-only (get-return (return-id uint))
    (map-get? returns { return-id: return-id })
)

(define-read-only (get-refund-amount (price uint) (condition uint))
    (calculate-refund-amount price condition)
)

(define-read-only (get-total-refunds)
    (var-get total-refunds)
)

(define-read-only (get-next-product-id)
    (var-get next-product-id)
)

(define-read-only (get-next-return-id)
    (var-get next-return-id)
)

