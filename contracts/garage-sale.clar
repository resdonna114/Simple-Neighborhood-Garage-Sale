;; Simple Neighborhood Garage Sale Coordination System

(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ITEM-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PRICE (err u102))
(define-constant ERR-SALE-ENDED (err u103))

(define-data-var sale-id-nonce uint u0)
(define-data-var item-id-nonce uint u0)

;; Sale data structure
(define-map sales
  uint
  {
    organizer: principal,
    title: (string-ascii 50),
    date: uint,
    location: (string-ascii 100),
    active: bool
  })

;; Item data structure
(define-map items
  uint
  {
    sale-id: uint,
    seller: principal,
    title: (string-ascii 50),
    description: (string-ascii 200),
    price: uint,
    suggested-price: (optional uint),
    buyer-interest: uint,
    sold: bool
  })

;; Buyer interest tracking
(define-map buyer-interests
  {item-id: uint, buyer: principal}
  bool)

;; Create new garage sale
(define-public (create-sale (title (string-ascii 50)) (date uint) (location (string-ascii 100)))
  (let ((sale-id (+ (var-get sale-id-nonce) u1)))
    (map-set sales sale-id {
      organizer: tx-sender,
      title: title,
      date: date,
      location: location,
      active: true
    })
    (var-set sale-id-nonce sale-id)
    (ok sale-id)))

;; Add item to sale
(define-public (add-item (sale-id uint) (title (string-ascii 50)) (description (string-ascii 200)) (price uint))
  (let ((item-id (+ (var-get item-id-nonce) u1))
        (sale (unwrap! (map-get? sales sale-id) ERR-ITEM-NOT-FOUND)))
    (asserts! (get active sale) ERR-SALE-ENDED)
    (asserts! (> price u0) ERR-INVALID-PRICE)
    (map-set items item-id {
      sale-id: sale-id,
      seller: tx-sender,
      title: title,
      description: description,
      price: price,
      suggested-price: none,
      buyer-interest: u0,
      sold: false
    })
    (var-set item-id-nonce item-id)
    (ok item-id)))

;; Update item price
(define-public (update-price (item-id uint) (new-price uint))
  (let ((item (unwrap! (map-get? items item-id) ERR-ITEM-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller item)) ERR-UNAUTHORIZED)
    (asserts! (> new-price u0) ERR-INVALID-PRICE)
    (asserts! (not (get sold item)) ERR-ITEM-NOT-FOUND)
    (map-set items item-id (merge item {price: new-price}))
    (ok true)))

;; Set price suggestion
(define-public (suggest-price (item-id uint) (suggested-price uint))
  (let ((item (unwrap! (map-get? items item-id) ERR-ITEM-NOT-FOUND)))
    (asserts! (> suggested-price u0) ERR-INVALID-PRICE)
    (map-set items item-id (merge item {suggested-price: (some suggested-price)}))
    (ok true)))

;; Express buyer interest
(define-public (express-interest (item-id uint))
  (let ((item (unwrap! (map-get? items item-id) ERR-ITEM-NOT-FOUND))
        (interest-key {item-id: item-id, buyer: tx-sender}))
    (asserts! (not (get sold item)) ERR-ITEM-NOT-FOUND)
    (asserts! (is-none (map-get? buyer-interests interest-key)) ERR-UNAUTHORIZED)
    (map-set buyer-interests interest-key true)
    (map-set items item-id (merge item {buyer-interest: (+ (get buyer-interest item) u1)}))
    (ok true)))

;; Mark item as sold
(define-public (mark-sold (item-id uint))
  (let ((item (unwrap! (map-get? items item-id) ERR-ITEM-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get seller item)) ERR-UNAUTHORIZED)
    (map-set items item-id (merge item {sold: true}))
    (ok true)))

;; Close sale
(define-public (close-sale (sale-id uint))
  (let ((sale (unwrap! (map-get? sales sale-id) ERR-ITEM-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get organizer sale)) ERR-UNAUTHORIZED)
    (map-set sales sale-id (merge sale {active: false}))
    (ok true)))

;; Read-only functions
(define-read-only (get-sale (sale-id uint))
  (map-get? sales sale-id))

(define-read-only (get-item (item-id uint))
  (map-get? items item-id))

(define-read-only (has-buyer-interest (item-id uint) (buyer principal))
  (is-some (map-get? buyer-interests {item-id: item-id, buyer: buyer})))

(define-read-only (get-current-block)
  stacks-block-height)
