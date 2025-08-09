;; DECENTRALIZED TRIVIA CHALLENGE PLATFORM
;; A comprehensive smart contract for hosting competitive trivia games
;; on the blockchain. Players can participate in time-limited quizzes,
;; compete for prize pools, and earn rewards based on performance.
;; Features include automated scoring, leaderboards, and prize distribution.

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-DUPLICATE-ENTRY (err u102))
(define-constant ERR-INVALID-ANSWER-CHOICE (err u103))
(define-constant ERR-CHALLENGE-NOT-ACTIVE (err u104))
(define-constant ERR-ALREADY-PARTICIPATED (err u105))
(define-constant ERR-QUESTION-LIMIT-EXCEEDED (err u106))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u107))
(define-constant ERR-SUBMISSION-DEADLINE-PASSED (err u108))
(define-constant ERR-INVALID-SCORE-RANGE (err u109))
(define-constant ERR-INVALID-INPUT (err u110))
(define-constant ERR-INVALID-DURATION (err u111))
(define-constant ERR-INVALID-FEE-AMOUNT (err u112))

;; =============================================================================
;; CONFIGURATION CONSTANTS
;; =============================================================================
(define-constant contract-administrator tx-sender)
(define-constant maximum-questions-per-challenge u20)
(define-constant maximum-leaderboard-entries u3)
(define-constant first-place-percentage u50)
(define-constant second-place-percentage u30)
(define-constant third-place-percentage u20)
(define-constant percentage-divisor u100)
(define-constant minimum-answer-value u1)
(define-constant maximum-answer-value u4)
(define-constant minimum-duration-blocks u1)
(define-constant maximum-duration-blocks u144000) ;; ~100 days assuming 10min blocks
(define-constant maximum-fee-amount u1000000000) ;; 1000 STX in microSTX
(define-constant minimum-challenge-name-length u1)
(define-constant minimum-question-length u1)
(define-constant minimum-option-length u1)

;; STATE VARIABLES
(define-data-var global-challenge-counter uint u0)
(define-data-var global-question-counter uint u0)
(define-data-var participation-fee-amount uint u1000000) ;; 1 STX in microSTX

;; INPUT VALIDATION FUNCTIONS

;; Validate challenge name
(define-private (is-valid-challenge-name (name (string-ascii 100)))
    (and 
        (>= (len name) minimum-challenge-name-length)
        (<= (len name) u100)
    )
)

;; Validate duration
(define-private (is-valid-duration (duration uint))
    (and 
        (>= duration minimum-duration-blocks)
        (<= duration maximum-duration-blocks)
    )
)

;; Validate question text
(define-private (is-valid-question-text (text (string-ascii 500)))
    (and 
        (>= (len text) minimum-question-length)
        (<= (len text) u500)
    )
)

;; Validate option text
(define-private (is-valid-option-text (text (string-ascii 100)))
    (and 
        (>= (len text) minimum-option-length)
        (<= (len text) u100)
    )
)

;; Validate fee amount
(define-private (is-valid-fee-amount (amount uint))
    (and 
        (> amount u0)
        (<= amount maximum-fee-amount)
    )
)

;; DATA STRUCTURES - CORE ENTITIES

;; Challenge metadata and configuration
(define-map trivia-challenges uint {
    challenge-title: (string-ascii 100),
    challenge-creator: principal,
    active-status: bool,
    start-block-height: uint,
    end-block-height: uint,
    accumulated-prize-pool: uint,
    question-count: uint
})

;; Question content and answer data
(define-map challenge-questions uint {
    parent-challenge-id: uint,
    question-content: (string-ascii 500),
    first-option: (string-ascii 100),
    second-option: (string-ascii 100),
    third-option: (string-ascii 100),
    fourth-option: (string-ascii 100),
    correct-answer-index: uint
})

;; Player participation and performance records
(define-map participant-submissions {challenge-id: uint, participant-address: principal} {
    submitted-answers: (list 20 uint),
    achieved-score: uint,
    submission-completed: bool,
    submission-block-height: uint
})

;; Challenge-question relationships
(define-map challenge-question-mapping uint (list 20 uint))

;; Player statistics and achievements
(define-map player-performance-stats principal {
    completed-challenges: uint,
    cumulative-score: uint,
    total-winnings: uint
})

;; Top performers per challenge
(define-map challenge-rankings uint (list 3 {participant: principal, final-score: uint}))

;; CHALLENGE MANAGEMENT FUNCTIONS

;; Initialize a new trivia challenge with specified duration
(define-public (initialize-new-challenge (challenge-name (string-ascii 100)) (duration-in-blocks uint))
    (let
        (
            (new-challenge-id (+ (var-get global-challenge-counter) u1))
            (challenge-start-block stacks-block-height)
            (challenge-end-block (+ stacks-block-height duration-in-blocks))
        )
        (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-valid-challenge-name challenge-name) ERR-INVALID-INPUT)
        (asserts! (is-valid-duration duration-in-blocks) ERR-INVALID-DURATION)
        
        (map-set trivia-challenges new-challenge-id {
            challenge-title: challenge-name,
            challenge-creator: tx-sender,
            active-status: true,
            start-block-height: challenge-start-block,
            end-block-height: challenge-end-block,
            accumulated-prize-pool: u0,
            question-count: u0
        })
        
        (map-set challenge-question-mapping new-challenge-id (list))
        (var-set global-challenge-counter new-challenge-id)
        
        (ok new-challenge-id)
    )
)

;; Add a multiple-choice question to an existing challenge
(define-public (append-question-to-challenge 
    (target-challenge-id uint) 
    (question-text (string-ascii 500))
    (option-a (string-ascii 100))
    (option-b (string-ascii 100))
    (option-c (string-ascii 100))
    (option-d (string-ascii 100))
    (correct-choice uint))
    (let
        (
            (new-question-id (+ (var-get global-question-counter) u1))
            (challenge-details (unwrap! (map-get? trivia-challenges target-challenge-id) ERR-RESOURCE-NOT-FOUND))
            (existing-question-list (default-to (list) (map-get? challenge-question-mapping target-challenge-id)))
        )
        (asserts! (or (is-eq tx-sender contract-administrator) 
                     (is-eq tx-sender (get challenge-creator challenge-details))) ERR-UNAUTHORIZED-ACCESS)
        
        ;; Input validation assertions
        (asserts! (is-valid-question-text question-text) ERR-INVALID-INPUT)
        (asserts! (is-valid-option-text option-a) ERR-INVALID-INPUT)
        (asserts! (is-valid-option-text option-b) ERR-INVALID-INPUT)
        (asserts! (is-valid-option-text option-c) ERR-INVALID-INPUT)
        (asserts! (is-valid-option-text option-d) ERR-INVALID-INPUT)
        
        (asserts! (and (>= correct-choice minimum-answer-value) 
                      (<= correct-choice maximum-answer-value)) ERR-INVALID-ANSWER-CHOICE)
        
        (asserts! (get active-status challenge-details) ERR-CHALLENGE-NOT-ACTIVE)
        (asserts! (< (len existing-question-list) maximum-questions-per-challenge) ERR-QUESTION-LIMIT-EXCEEDED)
        
        (map-set challenge-questions new-question-id {
            parent-challenge-id: target-challenge-id,
            question-content: question-text,
            first-option: option-a,
            second-option: option-b,
            third-option: option-c,
            fourth-option: option-d,
            correct-answer-index: correct-choice
        })
        
        (map-set challenge-question-mapping target-challenge-id 
            (unwrap! (as-max-len? (append existing-question-list new-question-id) u20) ERR-QUESTION-LIMIT-EXCEEDED))
        
        (map-set trivia-challenges target-challenge-id 
            (merge challenge-details {question-count: (+ (get question-count challenge-details) u1)}))
        
        (var-set global-question-counter new-question-id)
        
        (ok new-question-id)
    )
)

;; PLAYER PARTICIPATION FUNCTIONS

;; Register for a trivia challenge by paying entry fee
(define-public (register-for-challenge (target-challenge-id uint))
    (let
        (
            (challenge-info (unwrap! (map-get? trivia-challenges target-challenge-id) ERR-RESOURCE-NOT-FOUND))
            (required-fee (var-get participation-fee-amount))
        )
        (asserts! (get active-status challenge-info) ERR-CHALLENGE-NOT-ACTIVE)
        (asserts! (< stacks-block-height (get end-block-height challenge-info)) ERR-SUBMISSION-DEADLINE-PASSED)
        
        (asserts! (is-none (map-get? participant-submissions {challenge-id: target-challenge-id, participant-address: tx-sender})) 
                 ERR-ALREADY-PARTICIPATED)
        
        (try! (stx-transfer? required-fee tx-sender (as-contract tx-sender)))
        
        (map-set trivia-challenges target-challenge-id 
            (merge challenge-info {accumulated-prize-pool: (+ (get accumulated-prize-pool challenge-info) required-fee)}))
        
        (map-set participant-submissions {challenge-id: target-challenge-id, participant-address: tx-sender} {
            submitted-answers: (list),
            achieved-score: u0,
            submission-completed: false,
            submission-block-height: u0
        })
        
        (ok true)
    )
)

;; Submit answer choices for a challenge
(define-public (submit-challenge-answers (target-challenge-id uint) (answer-choices (list 20 uint)))
    (let
        (
            (challenge-data (unwrap! (map-get? trivia-challenges target-challenge-id) ERR-RESOURCE-NOT-FOUND))
            (participant-record (unwrap! (map-get? participant-submissions {challenge-id: target-challenge-id, participant-address: tx-sender}) 
                                        ERR-RESOURCE-NOT-FOUND))
            (calculated-performance-score (compute-final-score target-challenge-id answer-choices))
        )
        (asserts! (get active-status challenge-data) ERR-CHALLENGE-NOT-ACTIVE)
        (asserts! (< stacks-block-height (get end-block-height challenge-data)) ERR-SUBMISSION-DEADLINE-PASSED)
        (asserts! (not (get submission-completed participant-record)) ERR-ALREADY-PARTICIPATED)
        (asserts! (is-eq (len answer-choices) (get question-count challenge-data)) ERR-INVALID-ANSWER-CHOICE)
        
        (map-set participant-submissions {challenge-id: target-challenge-id, participant-address: tx-sender} {
            submitted-answers: answer-choices,
            achieved-score: calculated-performance-score,
            submission-completed: true,
            submission-block-height: stacks-block-height
        })
        
        (refresh-player-statistics tx-sender calculated-performance-score)
        (try! (refresh-challenge-leaderboard target-challenge-id tx-sender calculated-performance-score))
        
        (ok calculated-performance-score)
    )
)

;; CHALLENGE COMPLETION AND REWARDS

;; Finalize challenge and distribute rewards
(define-public (finalize-challenge-and-distribute-rewards (target-challenge-id uint))
    (let
        (
            (challenge-information (unwrap! (map-get? trivia-challenges target-challenge-id) ERR-RESOURCE-NOT-FOUND))
        )
        (asserts! (or (is-eq tx-sender contract-administrator) 
                     (is-eq tx-sender (get challenge-creator challenge-information))) ERR-UNAUTHORIZED-ACCESS)
        
        (map-set trivia-challenges target-challenge-id 
            (merge challenge-information {active-status: false}))
        
        (try! (execute-prize-distribution target-challenge-id))
        
        (ok true)
    )
)

;; SCORING AND RANKING SYSTEM

;; Calculate total score for submitted answers
(define-private (compute-final-score (challenge-id uint) (player-answers (list 20 uint)))
    (let
        (
            (question-list (default-to (list) (map-get? challenge-question-mapping challenge-id)))
            (question-count (len question-list))
            (answer-count (len player-answers))
            (min-length (if (<= question-count answer-count) question-count answer-count))
        )
        (fold + (map check-single-answer 
                    (unwrap-panic (slice? question-list u0 min-length))
                    (unwrap-panic (slice? player-answers u0 min-length))) u0)
    )
)

;; Check if a single answer is correct
(define-private (check-single-answer (question-id uint) (player-answer uint))
    (match (map-get? challenge-questions question-id)
        question-details
            (if (is-eq (get correct-answer-index question-details) player-answer) u1 u0)
        u0
    )
)

;; Update player's overall performance statistics
(define-private (refresh-player-statistics (player-address principal) (new-score uint))
    (let
        (
            (existing-stats (default-to {completed-challenges: u0, cumulative-score: u0, total-winnings: u0} 
                                       (map-get? player-performance-stats player-address)))
        )
        (map-set player-performance-stats player-address {
            completed-challenges: (+ (get completed-challenges existing-stats) u1),
            cumulative-score: (+ (get cumulative-score existing-stats) new-score),
            total-winnings: (get total-winnings existing-stats)
        })
        true
    )
)

;; Update challenge leaderboard with new participant
(define-private (refresh-challenge-leaderboard (challenge-id uint) (player-address principal) (player-score uint))
    (let
        (
            (current-rankings (default-to (list) (map-get? challenge-rankings challenge-id)))
            (new-ranking-entry {participant: player-address, final-score: player-score})
        )
        (map-set challenge-rankings challenge-id 
            (unwrap! (as-max-len? (append current-rankings new-ranking-entry) u3) ERR-INVALID-SCORE-RANGE))
        (ok true)
    )
)

;; PRIZE DISTRIBUTION SYSTEM

;; Distribute prizes to top-performing participants
(define-private (execute-prize-distribution (challenge-id uint))
    (let
        (
            (challenge-info (unwrap! (map-get? trivia-challenges challenge-id) ERR-RESOURCE-NOT-FOUND))
            (total-prize-amount (get accumulated-prize-pool challenge-info))
            (winner-rankings (default-to (list) (map-get? challenge-rankings challenge-id)))
        )
        (if (> (len winner-rankings) u0)
            (begin
                (try! (award-prize-to-position challenge-id u0 (/ (* total-prize-amount first-place-percentage) percentage-divisor)))
                (try! (award-prize-to-position challenge-id u1 (/ (* total-prize-amount second-place-percentage) percentage-divisor)))
                (try! (award-prize-to-position challenge-id u2 (/ (* total-prize-amount third-place-percentage) percentage-divisor)))
                (ok true)
            )
            (ok true)
        )
    )
)

;; Award prize to participant at specific leaderboard position
(define-private (award-prize-to-position (challenge-id uint) (leaderboard-position uint) (prize-amount uint))
    (let
        (
            (rankings-list (default-to (list) (map-get? challenge-rankings challenge-id)))
        )
        (match (element-at rankings-list leaderboard-position)
            winner-info 
                (begin
                    (try! (as-contract (stx-transfer? prize-amount tx-sender (get participant winner-info))))
                    (update-player-winnings (get participant winner-info) prize-amount)
                    (ok true)
                )
            (ok true)
        )
    )
)

;; Update player's total winnings
(define-private (update-player-winnings (winner-address principal) (winnings-amount uint))
    (let
        (
            (player-stats (default-to {completed-challenges: u0, cumulative-score: u0, total-winnings: u0} 
                                     (map-get? player-performance-stats winner-address)))
        )
        (map-set player-performance-stats winner-address 
            (merge player-stats {total-winnings: (+ (get total-winnings player-stats) winnings-amount)}))
        true
    )
)

;; DATA ACCESS FUNCTIONS (READ-ONLY)

;; Retrieve challenge information
(define-read-only (fetch-challenge-details (challenge-id uint))
    (map-get? trivia-challenges challenge-id)
)

;; Retrieve question information
(define-read-only (fetch-question-details (question-id uint))
    (map-get? challenge-questions question-id)
)

;; Retrieve all questions for a challenge
(define-read-only (fetch-challenge-question-list (challenge-id uint))
    (map-get? challenge-question-mapping challenge-id)
)

;; Retrieve participant's submission for a challenge
(define-read-only (fetch-participant-submission (challenge-id uint) (participant-address principal))
    (map-get? participant-submissions {challenge-id: challenge-id, participant-address: participant-address})
)

;; Retrieve player's performance statistics
(define-read-only (fetch-player-performance-data (player-address principal))
    (map-get? player-performance-stats player-address)
)

;; Retrieve challenge leaderboard
(define-read-only (fetch-challenge-leaderboard (challenge-id uint))
    (map-get? challenge-rankings challenge-id)
)

;; Retrieve current challenge counter
(define-read-only (get-total-challenges-created)
    (var-get global-challenge-counter)
)

;; Retrieve current question counter
(define-read-only (get-total-questions-created)
    (var-get global-question-counter)
)

;; Retrieve current participation fee
(define-read-only (get-current-participation-fee)
    (var-get participation-fee-amount)
)

;; Retrieve contract balance
(define-read-only (get-platform-balance)
    (stx-get-balance (as-contract tx-sender))
)

;; ADMINISTRATIVE FUNCTIONS

;; Update participation fee (administrator only)
(define-public (update-participation-fee (new-fee-amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-valid-fee-amount new-fee-amount) ERR-INVALID-FEE-AMOUNT)
        (var-set participation-fee-amount new-fee-amount)
        (ok true)
    )
)