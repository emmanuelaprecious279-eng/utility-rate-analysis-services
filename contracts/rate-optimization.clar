(define-data-var contract-owner principal tx-sender)

(define-map tariff-structures
    { tariff-id: uint }
    {
        utility-provider: (string-ascii 100),
        rate-schedule: (string-ascii 50),
        base-charge: uint,
        energy-rate: uint,
        demand-charge: uint,
        time-of-use-rates: (list 3 uint),
        seasonal-adjustments: (list 2 uint),
        effective-date: uint
    }
)

(define-map rate-comparisons
    { comparison-id: uint }
    {
        client: principal,
        current-tariff: uint,
        alternative-tariff: uint,
        annual-usage: uint,
        current-cost: uint,
        alternative-cost: uint,
        potential-savings: uint,
        analysis-date: uint
    }
)

(define-map contract-negotiations
    { negotiation-id: uint, comparison-id: uint }
    {
        negotiator: principal,
        target-rate: uint,
        proposed-terms: (list 5 (string-ascii 100)),
        utility-response: (string-ascii 200),
        negotiation-status: (string-ascii 20),
        final-rate: uint
    }
)

(define-map billing-verifications
    { verification-id: uint, comparison-id: uint }
    {
        billing-period: uint,
        billed-amount: uint,
        calculated-amount: uint,
        discrepancy: int,
        verification-status: bool,
        verified-by: principal,
        verification-date: uint
    }
)

(define-data-var next-tariff-id uint u1)
(define-data-var next-comparison-id uint u1)
(define-data-var next-negotiation-id uint u1)
(define-data-var next-verification-id uint u1)

(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-INVALID-DATA (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))

(define-public (register-tariff-structure (utility-provider (string-ascii 100))
                                         (rate-schedule (string-ascii 50))
                                         (base-charge uint)
                                         (energy-rate uint)
                                         (demand-charge uint)
                                         (time-of-use-rates (list 3 uint))
                                         (seasonal-adjustments (list 2 uint)))
    (let ((tariff-id (var-get next-tariff-id)))
        (map-set tariff-structures
            { tariff-id: tariff-id }
            {
                utility-provider: utility-provider,
                rate-schedule: rate-schedule,
                base-charge: base-charge,
                energy-rate: energy-rate,
                demand-charge: demand-charge,
                time-of-use-rates: time-of-use-rates,
                seasonal-adjustments: seasonal-adjustments,
                effective-date: stacks-block-height
            }
        )
        (var-set next-tariff-id (+ tariff-id u1))
        (ok tariff-id)
    )
)

(define-public (analyze-rate-comparison (current-tariff uint)
                                       (alternative-tariff uint)
                                       (annual-usage uint))
    (let ((comparison-id (var-get next-comparison-id)))
        (match (map-get? tariff-structures { tariff-id: current-tariff })
            current-data
            (match (map-get? tariff-structures { tariff-id: alternative-tariff })
                alternative-data
                (let (
                    (current-cost (+ (get base-charge current-data) 
                                    (* annual-usage (get energy-rate current-data))))
                    (alternative-cost (+ (get base-charge alternative-data) 
                                        (* annual-usage (get energy-rate alternative-data))))
                )
                    (map-set rate-comparisons
                        { comparison-id: comparison-id }
                        {
                            client: tx-sender,
                            current-tariff: current-tariff,
                            alternative-tariff: alternative-tariff,
                            annual-usage: annual-usage,
                            current-cost: current-cost,
                            alternative-cost: alternative-cost,
                            potential-savings: (if (> current-cost alternative-cost)
                                                (- current-cost alternative-cost)
                                                u0),
                            analysis-date: stacks-block-height
                        }
                    )
                    (var-set next-comparison-id (+ comparison-id u1))
                    (ok comparison-id)
                )
                ERR-NOT-FOUND
            )
            ERR-NOT-FOUND
        )
    )
)

(define-public (initiate-contract-negotiation (comparison-id uint)
                                             (target-rate uint)
                                             (proposed-terms (list 5 (string-ascii 100))))
    (let ((negotiation-id (var-get next-negotiation-id)))
        (match (map-get? rate-comparisons { comparison-id: comparison-id })
            comparison-data
            (if (is-eq (get client comparison-data) tx-sender)
                (begin
                    (map-set contract-negotiations
                        { negotiation-id: negotiation-id, comparison-id: comparison-id }
                        {
                            negotiator: tx-sender,
                            target-rate: target-rate,
                            proposed-terms: proposed-terms,
                            utility-response: "",
                            negotiation-status: "pending",
                            final-rate: u0
                        }
                    )
                    (var-set next-negotiation-id (+ negotiation-id u1))
                    (ok negotiation-id)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-NOT-FOUND
        )
    )
)

(define-public (verify-billing-accuracy (comparison-id uint)
                                       (billing-period uint)
                                       (billed-amount uint)
                                       (calculated-amount uint))
    (let ((verification-id (var-get next-verification-id)))
        (match (map-get? rate-comparisons { comparison-id: comparison-id })
            comparison-data
            (begin
                (map-set billing-verifications
                    { verification-id: verification-id, comparison-id: comparison-id }
                    {
                        billing-period: billing-period,
                        billed-amount: billed-amount,
                        calculated-amount: calculated-amount,
                        discrepancy: (- (to-int billed-amount) (to-int calculated-amount)),
                        verification-status: (is-eq billed-amount calculated-amount),
                        verified-by: tx-sender,
                        verification-date: stacks-block-height
                    }
                )
                (var-set next-verification-id (+ verification-id u1))
                (ok verification-id)
            )
            ERR-NOT-FOUND
        )
    )
)

(define-public (update-negotiation-status (negotiation-id uint)
                                        (comparison-id uint)
                                        (utility-response (string-ascii 200))
                                        (status (string-ascii 20))
                                        (final-rate uint))
    (if (is-eq tx-sender (var-get contract-owner))
        (match (map-get? contract-negotiations { negotiation-id: negotiation-id, comparison-id: comparison-id })
            negotiation-data
            (begin
                (map-set contract-negotiations
                    { negotiation-id: negotiation-id, comparison-id: comparison-id }
                    (merge negotiation-data {
                        utility-response: utility-response,
                        negotiation-status: status,
                        final-rate: final-rate
                    })
                )
                (ok true)
            )
            ERR-NOT-FOUND
        )
        ERR-NOT-AUTHORIZED
    )
)

(define-read-only (get-tariff-structure (tariff-id uint))
    (map-get? tariff-structures { tariff-id: tariff-id })
)

(define-read-only (get-rate-comparison (comparison-id uint))
    (map-get? rate-comparisons { comparison-id: comparison-id })
)

(define-read-only (get-contract-negotiation (negotiation-id uint) (comparison-id uint))
    (map-get? contract-negotiations { negotiation-id: negotiation-id, comparison-id: comparison-id })
)

(define-read-only (get-billing-verification (verification-id uint) (comparison-id uint))
    (map-get? billing-verifications { verification-id: verification-id, comparison-id: comparison-id })
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
