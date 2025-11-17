;; Heritage Tourism Coordinator
;; Cultural heritage tourism platform for tours, guides, and preservation

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-tour-full (err u105))
(define-constant err-not-certified (err u106))

;; Data Variables
(define-data-var tour-nonce uint u0)
(define-data-var site-nonce uint u0)
(define-data-var project-nonce uint u0)

;; Data Maps

;; Tour guides
(define-map guides
    principal
    {
        certified: bool,
        specialization: (string-ascii 100),
        tours-conducted: uint,
        rating: uint,
        active: bool
    }
)

;; Heritage tours
(define-map tours
    uint
    {
        guide: principal,
        site-id: uint,
        title: (string-ascii 100),
        description: (string-ascii 500),
        max-visitors: uint,
        booked-visitors: uint,
        tour-date: uint,
        duration: uint,
        price: uint,
        active: bool
    }
)

;; Tour bookings
(define-map bookings
    {tour-id: uint, visitor: principal}
    {
        booked-at: uint,
        attended: bool,
        feedback-rating: uint
    }
)

;; Heritage sites
(define-map heritage-sites
    uint
    {
        custodian: principal,
        name: (string-ascii 100),
        location: (string-ascii 200),
        historical-period: (string-ascii 100),
        description: (string-ascii 500),
        preservation-status: (string-ascii 50),
        tours-hosted: uint,
        active: bool
    }
)

;; Preservation projects
(define-map preservation-projects
    uint
    {
        site-id: uint,
        project-lead: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        funding-goal: uint,
        funding-raised: uint,
        status: (string-ascii 20),
        created-at: uint
    }
)

;; Visitor records
(define-map visitors
    principal
    {
        tours-attended: uint,
        total-spent: uint,
        favorite-period: (string-ascii 100),
        joined-at: uint
    }
)

;; Revenue distribution
(define-map site-revenue
    uint
    {
        total-revenue: uint,
        preservation-fund: uint,
        guide-compensation: uint,
        community-share: uint
    }
)

;; Read-only functions

(define-read-only (get-guide (guide principal))
    (map-get? guides guide)
)

(define-read-only (get-tour (tour-id uint))
    (map-get? tours tour-id)
)

(define-read-only (get-heritage-site (site-id uint))
    (map-get? heritage-sites site-id)
)

(define-read-only (get-booking (tour-id uint) (visitor principal))
    (map-get? bookings {tour-id: tour-id, visitor: visitor})
)

(define-read-only (get-preservation-project (project-id uint))
    (map-get? preservation-projects project-id)
)

(define-read-only (get-visitor-record (visitor principal))
    (map-get? visitors visitor)
)

(define-read-only (is-guide-certified (guide principal))
    (match (map-get? guides guide)
        guide-data (ok (get certified guide-data))
        (ok false)
    )
)

;; Public functions

;; Register as heritage guide
(define-public (register-guide (specialization (string-ascii 100)))
    (let
        (
            (guide tx-sender)
        )
        (asserts! (> (len specialization) u0) err-invalid-input)
        (asserts! (is-none (map-get? guides guide)) err-already-exists)
        
        (map-set guides guide {
            certified: false,
            specialization: specialization,
            tours-conducted: u0,
            rating: u50,
            active: true
        })
        
        (ok true)
    )
)

;; Certify guide
(define-public (certify-guide (guide principal) (certified bool))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-some (map-get? guides guide)) err-not-found)
        
        (match (map-get? guides guide)
            guide-data
                (ok (map-set guides guide
                    (merge guide-data {certified: certified})))
            err-not-found
        )
    )
)

;; Register heritage site
(define-public (register-heritage-site
    (name (string-ascii 100))
    (location (string-ascii 200))
    (historical-period (string-ascii 100))
    (description (string-ascii 500))
    (preservation-status (string-ascii 50)))
    (let
        (
            (site-id (+ (var-get site-nonce) u1))
            (custodian tx-sender)
        )
        (asserts! (> (len name) u0) err-invalid-input)
        
        (map-set heritage-sites site-id {
            custodian: custodian,
            name: name,
            location: location,
            historical-period: historical-period,
            description: description,
            preservation-status: preservation-status,
            tours-hosted: u0,
            active: true
        })
        
        (map-set site-revenue site-id {
            total-revenue: u0,
            preservation-fund: u0,
            guide-compensation: u0,
            community-share: u0
        })
        
        (var-set site-nonce site-id)
        (ok site-id)
    )
)

;; Create heritage tour
(define-public (create-tour
    (site-id uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (max-visitors uint)
    (tour-date uint)
    (duration uint)
    (price uint))
    (let
        (
            (tour-id (+ (var-get tour-nonce) u1))
            (guide tx-sender)
        )
        (asserts! (> (len title) u0) err-invalid-input)
        (asserts! (> max-visitors u0) err-invalid-input)
        
        (match (map-get? guides guide)
            guide-data
                (begin
                    (asserts! (get certified guide-data) err-not-certified)
                    (asserts! (get active guide-data) err-unauthorized)
                    
                    (match (map-get? heritage-sites site-id)
                        site-data
                            (begin
                                (asserts! (get active site-data) err-unauthorized)
                                
                                (map-set tours tour-id {
                                    guide: guide,
                                    site-id: site-id,
                                    title: title,
                                    description: description,
                                    max-visitors: max-visitors,
                                    booked-visitors: u0,
                                    tour-date: tour-date,
                                    duration: duration,
                                    price: price,
                                    active: true
                                })
                                
                                (map-set guides guide
                                    (merge guide-data
                                        {tours-conducted: (+ (get tours-conducted guide-data) u1)}))
                                
                                (var-set tour-nonce tour-id)
                                (ok tour-id)
                            )
                        err-not-found
                    )
                )
            err-not-certified
        )
    )
)

;; Book tour
(define-public (book-tour (tour-id uint))
    (let
        (
            (visitor tx-sender)
        )
        (match (map-get? tours tour-id)
            tour-data
                (begin
                    (asserts! (get active tour-data) err-unauthorized)
                    (asserts! (< (get booked-visitors tour-data) (get max-visitors tour-data)) err-tour-full)
                    (asserts! (is-none (map-get? bookings {tour-id: tour-id, visitor: visitor})) err-already-exists)
                    
                    (map-set bookings {tour-id: tour-id, visitor: visitor} {
                        booked-at: stacks-block-height,
                        attended: false,
                        feedback-rating: u0
                    })
                    
                    (map-set tours tour-id
                        (merge tour-data
                            {booked-visitors: (+ (get booked-visitors tour-data) u1)}))
                    
                    (match (map-get? visitors visitor)
                        visitor-data
                            (begin
                                (map-set visitors visitor
                                    (merge visitor-data
                                        {total-spent: (+ (get total-spent visitor-data) (get price tour-data))}))
                                true)
                        (begin
                            (map-set visitors visitor {
                                tours-attended: u0,
                                total-spent: (get price tour-data),
                                favorite-period: "",
                                joined-at: stacks-block-height
                            })
                            true)
                    )
                    
                    (ok true)
                )
            err-not-found
        )
    )
)

;; Mark attendance
(define-public (mark-attendance (tour-id uint) (visitor principal))
    (let
        (
            (guide tx-sender)
        )
        (match (map-get? tours tour-id)
            tour-data
                (begin
                    (asserts! (is-eq (get guide tour-data) guide) err-unauthorized)
                    
                    (match (map-get? bookings {tour-id: tour-id, visitor: visitor})
                        booking-data
                            (begin
                                (map-set bookings {tour-id: tour-id, visitor: visitor}
                                    (merge booking-data {attended: true}))
                                
                                (match (map-get? visitors visitor)
                                    visitor-data
                                        (begin
                                            (map-set visitors visitor
                                                (merge visitor-data
                                                    {tours-attended: (+ (get tours-attended visitor-data) u1)}))
                                            true)
                                    true
                                )
                                
                                (ok true)
                            )
                        err-not-found
                    )
                )
            err-not-found
        )
    )
)

;; Create preservation project
(define-public (create-preservation-project
    (site-id uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (funding-goal uint))
    (let
        (
            (project-id (+ (var-get project-nonce) u1))
            (project-lead tx-sender)
        )
        (asserts! (> (len title) u0) err-invalid-input)
        (asserts! (> funding-goal u0) err-invalid-input)
        (asserts! (is-some (map-get? heritage-sites site-id)) err-not-found)
        
        (map-set preservation-projects project-id {
            site-id: site-id,
            project-lead: project-lead,
            title: title,
            description: description,
            funding-goal: funding-goal,
            funding-raised: u0,
            status: "active",
            created-at: stacks-block-height
        })
        
        (var-set project-nonce project-id)
        (ok project-id)
    )
)

;; Update tour status
(define-public (update-tour-status (tour-id uint) (active bool))
    (match (map-get? tours tour-id)
        tour-data
            (begin
                (asserts! (is-eq tx-sender (get guide tour-data)) err-unauthorized)
                (ok (map-set tours tour-id
                    (merge tour-data {active: active})))
            )
        err-not-found
    )
)

;; Update site status
(define-public (update-site-status (site-id uint) (active bool))
    (match (map-get? heritage-sites site-id)
        site-data
            (begin
                (asserts! (is-eq tx-sender (get custodian site-data)) err-unauthorized)
                (ok (map-set heritage-sites site-id
                    (merge site-data {active: active})))
            )
        err-not-found
    )
)
