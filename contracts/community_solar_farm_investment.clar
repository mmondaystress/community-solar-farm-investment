;; title: community_solar_farm_investment
;; version: 1.0.0
;; summary: Smart contract for Community Solar Farm Investment

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INSUFFICIENT-FUNDS u402)
(define-constant ERR-INVALID-AMOUNT u403)
(define-constant ERR-PROJECT-CLOSED u405)

(define-data-var total-projects uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map projects
  { project-id: uint }
  {
    name: (string-ascii 100),
    target-amount: uint,
    raised-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    owner: principal
  }
)

(define-map investments
  { investor: principal, project-id: uint }
  {
    amount: uint,
    invested-at: uint
  }
)

(define-map investor-balance
  { investor: principal }
  { stx-balance: uint }
)

(define-public (create-project (name (string-ascii 100)) (target-amount uint))
  (let ((project-id (+ (var-get total-projects) u1)))
    (if (> target-amount u0)
      (begin
        (map-set projects
          { project-id: project-id }
          {
            name: name,
            target-amount: target-amount,
            raised-amount: u0,
            status: "open",
            created-at: burn-block-height,
            owner: tx-sender
          }
        )
        (var-set total-projects project-id)
        (ok project-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (invest-in-project (project-id uint) (amount uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (let ((proj (unwrap-panic project)))
        (if (and (> amount u0) (is-eq (get status proj) "open"))
          (begin
            (map-set projects
              { project-id: project-id }
              (merge proj { raised-amount: (+ (get raised-amount proj) amount) })
            )
            (map-set investments
              { investor: tx-sender, project-id: project-id }
              { amount: amount, invested-at: burn-block-height }
            )
            (ok true)
          )
          (err ERR-INVALID-AMOUNT)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (close-project (project-id uint))
  (let ((project (map-get? projects { project-id: project-id })))
    (if (is-some project)
      (let ((proj (unwrap-panic project)))
        (if (is-eq (get owner proj) tx-sender)
          (begin
            (map-set projects
              { project-id: project-id }
              (merge proj { status: "closed" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (withdraw-investment (project-id uint))
  (let ((investment (map-get? investments { investor: tx-sender, project-id: project-id })))
    (if (is-some investment)
      (let ((inv (unwrap-panic investment)))
        (ok (get amount inv))
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-investment (investor principal) (project-id uint))
  (map-get? investments { investor: investor, project-id: project-id })
)

(define-read-only (get-total-projects)
  (ok (var-get total-projects))
)
