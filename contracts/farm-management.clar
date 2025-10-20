(define-data-var contract-owner principal tx-sender)

(define-map farm-clients
    { client-id: uint }
    {
        owner: principal,
        farm-name: (string-ascii 100),
        location: (string-ascii 100),
        farm-size: uint,
        primary-crops: (list 5 (string-ascii 50)),
        created-at: uint
    }
)

(define-map financial-analyses
    { analysis-id: uint, client-id: uint }
    {
        revenue: uint,
        expenses: uint,
        profit-margin: uint,
        debt-ratio: uint,
        cash-flow: int,
        analysis-date: uint,
        consultant: principal
    }
)

(define-map strategic-plans
    { plan-id: uint, client-id: uint }
    {
        objectives: (list 5 (string-ascii 100)),
        investment-required: uint,
        timeline-months: uint,
        expected-roi: uint,
        status: (string-ascii 20),
        created-by: principal
    }
)

(define-map succession-plans
    { succession-id: uint, client-id: uint }
    {
        successor: principal,
        transition-timeline: uint,
        asset-valuation: uint,
        legal-status: bool,
        training-completed: bool,
        created-at: uint
    }
)

(define-map performance-benchmarks
    { benchmark-id: uint, client-id: uint }
    {
        metric-type: (string-ascii 50),
        current-value: uint,
        industry-average: uint,
        target-value: uint,
        improvement-needed: bool,
        measured-at: uint
    }
)

(define-data-var next-client-id uint u1)
(define-data-var next-analysis-id uint u1)
(define-data-var next-plan-id uint u1)
(define-data-var next-succession-id uint u1)
(define-data-var next-benchmark-id uint u1)

(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-CLIENT-NOT-FOUND (err u404))
(define-constant ERR-INVALID-DATA (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))

(define-public (register-farm-client (farm-name (string-ascii 100))
                                    (location (string-ascii 100))
                                    (farm-size uint)
                                    (primary-crops (list 5 (string-ascii 50))))
    (let ((client-id (var-get next-client-id)))
        (map-set farm-clients
            { client-id: client-id }
            {
                owner: tx-sender,
                farm-name: farm-name,
                location: location,
                farm-size: farm-size,
                primary-crops: primary-crops,
                created-at: stacks-block-height
            }
        )
        (var-set next-client-id (+ client-id u1))
        (ok client-id)
    )
)

(define-public (conduct-financial-analysis (client-id uint)
                                         (revenue uint)
                                         (expenses uint)
                                         (debt-ratio uint)
                                         (cash-flow int))
    (let ((analysis-id (var-get next-analysis-id)))
        (match (map-get? farm-clients { client-id: client-id })
            client-data
            (begin
                (map-set financial-analyses
                    { analysis-id: analysis-id, client-id: client-id }
                    {
                        revenue: revenue,
                        expenses: expenses,
                        profit-margin: (if (> revenue u0) (/ (* (- revenue expenses) u100) revenue) u0),
                        debt-ratio: debt-ratio,
                        cash-flow: cash-flow,
                        analysis-date: stacks-block-height,
                        consultant: tx-sender
                    }
                )
                (var-set next-analysis-id (+ analysis-id u1))
                (ok analysis-id)
            )
            ERR-CLIENT-NOT-FOUND
        )
    )
)

(define-public (create-strategic-plan (client-id uint)
                                    (objectives (list 5 (string-ascii 100)))
                                    (investment-required uint)
                                    (timeline-months uint)
                                    (expected-roi uint))
    (let ((plan-id (var-get next-plan-id)))
        (match (map-get? farm-clients { client-id: client-id })
            client-data
            (if (is-eq (get owner client-data) tx-sender)
                (begin
                    (map-set strategic-plans
                        { plan-id: plan-id, client-id: client-id }
                        {
                            objectives: objectives,
                            investment-required: investment-required,
                            timeline-months: timeline-months,
                            expected-roi: expected-roi,
                            status: "draft",
                            created-by: tx-sender
                        }
                    )
                    (var-set next-plan-id (+ plan-id u1))
                    (ok plan-id)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-CLIENT-NOT-FOUND
        )
    )
)

(define-public (setup-succession-plan (client-id uint)
                                    (successor principal)
                                    (transition-timeline uint)
                                    (asset-valuation uint))
    (let ((succession-id (var-get next-succession-id)))
        (match (map-get? farm-clients { client-id: client-id })
            client-data
            (if (is-eq (get owner client-data) tx-sender)
                (begin
                    (map-set succession-plans
                        { succession-id: succession-id, client-id: client-id }
                        {
                            successor: successor,
                            transition-timeline: transition-timeline,
                            asset-valuation: asset-valuation,
                            legal-status: false,
                            training-completed: false,
                            created-at: stacks-block-height
                        }
                    )
                    (var-set next-succession-id (+ succession-id u1))
                    (ok succession-id)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-CLIENT-NOT-FOUND
        )
    )
)

(define-public (add-performance-benchmark (client-id uint)
                                        (metric-type (string-ascii 50))
                                        (current-value uint)
                                        (industry-average uint)
                                        (target-value uint))
    (let ((benchmark-id (var-get next-benchmark-id)))
        (match (map-get? farm-clients { client-id: client-id })
            client-data
            (begin
                (map-set performance-benchmarks
                    { benchmark-id: benchmark-id, client-id: client-id }
                    {
                        metric-type: metric-type,
                        current-value: current-value,
                        industry-average: industry-average,
                        target-value: target-value,
                        improvement-needed: (< current-value target-value),
                        measured-at: stacks-block-height
                    }
                )
                (var-set next-benchmark-id (+ benchmark-id u1))
                (ok benchmark-id)
            )
            ERR-CLIENT-NOT-FOUND
        )
    )
)

(define-public (update-succession-status (succession-id uint)
                                       (client-id uint)
                                       (legal-status bool)
                                       (training-completed bool))
    (match (map-get? succession-plans { succession-id: succession-id, client-id: client-id })
        plan-data
        (match (map-get? farm-clients { client-id: client-id })
            client-data
            (if (is-eq (get owner client-data) tx-sender)
                (begin
                    (map-set succession-plans
                        { succession-id: succession-id, client-id: client-id }
                        (merge plan-data {
                            legal-status: legal-status,
                            training-completed: training-completed
                        })
                    )
                    (ok true)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-CLIENT-NOT-FOUND
        )
        ERR-CLIENT-NOT-FOUND
    )
)

(define-read-only (get-client-info (client-id uint))
    (map-get? farm-clients { client-id: client-id })
)

(define-read-only (get-financial-analysis (analysis-id uint) (client-id uint))
    (map-get? financial-analyses { analysis-id: analysis-id, client-id: client-id })
)

(define-read-only (get-strategic-plan (plan-id uint) (client-id uint))
    (map-get? strategic-plans { plan-id: plan-id, client-id: client-id })
)

(define-read-only (get-succession-plan (succession-id uint) (client-id uint))
    (map-get? succession-plans { succession-id: succession-id, client-id: client-id })
)

(define-read-only (get-performance-benchmark (benchmark-id uint) (client-id uint))
    (map-get? performance-benchmarks { benchmark-id: benchmark-id, client-id: client-id })
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
