(define-data-var next-program-id uint u0)
(define-data-var next-member-id uint u0)
(define-data-var total-roi-points uint u0)

(define-map programs
  { program-id: uint }
  {
    program-name: (string-ascii 100),
    consultant-principal: principal,
    technology: (string-ascii 50),
    tier-count: uint,
    total-members: uint,
    program-status: (string-ascii 20)
  }
)

(define-map members
  { program-id: uint, member-principal: principal }
  {
    points-balance: uint,
    tier-level: uint,
    member-since: uint,
    last-engagement: uint,
    redemption-count: uint
  }
)

(define-map tier-benefits
  { program-id: uint, tier-level: uint }
  {
    benefit-name: (string-ascii 50),
    point-multiplier: uint,
    exclusive-reward: bool
  }
)

(define-public (create-program (program-name (string-ascii 100)) (technology (string-ascii 50)) (tier-count uint))
  (let ((program-id (var-get next-program-id)))
    (if (and (> tier-count u0) (<= tier-count u10))
      (begin
        (map-insert programs
          { program-id: program-id }
          {
            program-name: program-name,
            consultant-principal: tx-sender,
            technology: technology,
            tier-count: tier-count,
            total-members: u0,
            program-status: "active"
          }
        )
        (var-set next-program-id (+ program-id u1))
        (ok program-id)
      )
      (err u1)
    )
  )
)

(define-public (enroll-member (program-id uint))
  (match (map-get? programs { program-id: program-id })
    program (begin
      (map-insert members
        { program-id: program-id, member-principal: tx-sender }
        {
          points-balance: u0,
          tier-level: u1,
          member-since: u0,
          last-engagement: u0,
          redemption-count: u0
        }
      )
      (map-insert programs
        { program-id: program-id }
        (merge program { total-members: (+ (get total-members program) u1) })
      )
      (ok true)
    )
    (err u2)
  )
)

(define-public (award-points (program-id uint) (member-principal principal) (points uint))
  (match (map-get? members { program-id: program-id, member-principal: member-principal })
    member (begin
      (map-insert members
        { program-id: program-id, member-principal: member-principal }
        (merge member { points-balance: (+ (get points-balance member) points), last-engagement: u0 })
      )
      (ok true)
    )
    (err u3)
  )
)

(define-public (promote-tier (program-id uint) (member-principal principal) (new-tier uint))
  (match (map-get? programs { program-id: program-id })
    program (match (map-get? members { program-id: program-id, member-principal: member-principal })
      member (if (<= new-tier (get tier-count program))
        (begin
          (map-insert members
            { program-id: program-id, member-principal: member-principal }
            (merge member { tier-level: new-tier })
          )
          (ok true)
        )
        (err u4)
      )
      (err u3)
    )
    (err u2)
  )
)

(define-public (redeem-points (program-id uint) (member-principal principal) (points uint))
  (match (map-get? members { program-id: program-id, member-principal: member-principal })
    member (if (>= (get points-balance member) points)
      (begin
        (map-insert members
          { program-id: program-id, member-principal: member-principal }
          (merge member { points-balance: (- (get points-balance member) points), redemption-count: (+ (get redemption-count member) u1) })
        )
        (var-set total-roi-points (+ (var-get total-roi-points) points))
        (ok true)
      )
      (err u5)
    )
    (err u3)
  )
)

(define-public (set-tier-benefit (program-id uint) (tier-level uint) (benefit-name (string-ascii 50)) (point-multiplier uint))
  (match (map-get? programs { program-id: program-id })
    program (if (and (<= tier-level (get tier-count program)) (> point-multiplier u0))
      (begin
        (map-insert tier-benefits
          { program-id: program-id, tier-level: tier-level }
          {
            benefit-name: benefit-name,
            point-multiplier: point-multiplier,
            exclusive-reward: false
          }
        )
        (ok true)
      )
      (err u6)
    )
    (err u2)
  )
)

(define-read-only (get-program (program-id uint))
  (map-get? programs { program-id: program-id })
)

(define-read-only (get-member (program-id uint) (member-principal principal))
  (map-get? members { program-id: program-id, member-principal: member-principal })
)

(define-read-only (get-total-roi-points)
  (ok (var-get total-roi-points))
)

