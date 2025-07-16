
;; token definitions
(define-fungible-token filemint-token)

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_FILE (err u101))
(define-constant ERR_FILE_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_ALREADY_BACKED_UP (err u104))
(define-constant ERR_INVALID_PROOF (err u105))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u106))
(define-constant ERR_BACKUP_EXPIRED (err u107))
(define-constant ERR_INSUFFICIENT_STAKE (err u108))
(define-constant ERR_VERSION_NOT_FOUND (err u109))
(define-constant ERR_INVALID_VERSION (err u110))
(define-constant ERR_VERSION_LIMIT_EXCEEDED (err u111))
(define-constant ERR_CANNOT_DELETE_LATEST (err u112))

(define-constant BACKUP_DURATION u144) ;; ~24 hours in blocks
(define-constant MIN_STAKE_AMOUNT u1000)
(define-constant REWARD_PER_BLOCK u10)
(define-constant PROOF_INTERVAL u72) ;; ~12 hours
(define-constant MAX_VERSIONS_PER_FILE u10)
(define-constant VERSION_CLEANUP_THRESHOLD u5)

;; data vars
(define-data-var total-files-backed-up uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var contract-balance uint u0)
(define-data-var total-versions-created uint u0)

;; data maps
(define-map files
  { file-hash: (buff 32) }
  {
    owner: principal,
    size: uint,
    backup-nodes: (list 5 principal),
    created-at: uint,
    expires-at: uint,
    reward-pool: uint,
    is-active: bool
  }
)

(define-map storage-providers
  { provider: principal }
  {
    total-stored: uint,
    reputation-score: uint,
    stake-amount: uint,
    last-proof-block: uint,
    rewards-earned: uint,
    is-active: bool
  }
)

(define-map file-backups
  { file-hash: (buff 32), provider: principal }
  {
    backup-hash: (buff 32),
    stored-at: uint,
    last-proof: uint,
    proof-count: uint,
    rewards-claimed: uint
  }
)

(define-map proof-submissions
  { file-hash: (buff 32), provider: principal, block-height: uint }
  {
    proof-hash: (buff 32),
    is-valid: bool,
    verified-at: uint
  }
)

(define-map file-versions
  { file-hash: (buff 32), version: uint }
  {
    parent-hash: (buff 32),
    version-hash: (buff 32),
    owner: principal,
    created-at: uint,
    size: uint,
    is-active: bool,
    change-description: (string-ascii 256)
  }
)

(define-map version-metadata
  { file-hash: (buff 32) }
  {
    latest-version: uint,
    total-versions: uint,
    first-version-hash: (buff 32),
    created-by: principal,
    last-updated: uint
  }
)

(define-map version-links
  { file-hash: (buff 32), version: uint }
  {
    previous-version: (optional uint),
    next-version: (optional uint)
  }
)

;; public functions

(define-public (register-storage-provider (stake-amount uint))
  (let ((provider tx-sender))
    (asserts! (>= stake-amount MIN_STAKE_AMOUNT) ERR_INSUFFICIENT_STAKE)
    (try! (ft-transfer? filemint-token stake-amount provider (as-contract tx-sender)))
    (map-set storage-providers
      { provider: provider }
      {
        total-stored: u0,
        reputation-score: u100,
        stake-amount: stake-amount,
        last-proof-block: stacks-block-height,
        rewards-earned: u0,
        is-active: true
      }
    )
    (ok true)
  )
)

(define-public (submit-file-for-backup (file-hash (buff 32)) (file-size uint) (reward-amount uint))
  (let ((file-owner tx-sender))
    (asserts! (is-none (map-get? files { file-hash: file-hash })) ERR_ALREADY_BACKED_UP)
    (asserts! (> file-size u0) ERR_INVALID_FILE)
    (try! (ft-transfer? filemint-token reward-amount file-owner (as-contract tx-sender)))
    (map-set files
      { file-hash: file-hash }
      {
        owner: file-owner,
        size: file-size,
        backup-nodes: (list),
        created-at: stacks-block-height,
        expires-at: (+ stacks-block-height BACKUP_DURATION),
        reward-pool: reward-amount,
        is-active: true
      }
    )
    (var-set total-files-backed-up (+ (var-get total-files-backed-up) u1))
    (ok true)
  )
)

(define-public (backup-file (file-hash (buff 32)) (backup-hash (buff 32)))
  (let (
    (provider tx-sender)
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (provider-data (unwrap! (map-get? storage-providers { provider: provider }) ERR_UNAUTHORIZED))
  )
    (asserts! (get is-active provider-data) ERR_UNAUTHORIZED)
    (asserts! (get is-active file-data) ERR_INVALID_FILE)
    (asserts! (< stacks-block-height (get expires-at file-data)) ERR_BACKUP_EXPIRED)
    
    (map-set file-backups
      { file-hash: file-hash, provider: provider }
      {
        backup-hash: backup-hash,
        stored-at: stacks-block-height,
        last-proof: stacks-block-height,
        proof-count: u0,
        rewards-claimed: u0
      }
    )
    
    (map-set storage-providers
      { provider: provider }
      (merge provider-data {
        total-stored: (+ (get total-stored provider-data) (get size file-data))
      })
    )
    
    (ok true)
  )
)

(define-public (submit-proof-of-storage (file-hash (buff 32)) (proof-hash (buff 32)))
  (let (
    (provider tx-sender)
    (backup-data (unwrap! (map-get? file-backups { file-hash: file-hash, provider: provider }) ERR_FILE_NOT_FOUND))
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
  )
    (asserts! (get is-active file-data) ERR_INVALID_FILE)
    (asserts! (>= (- stacks-block-height (get last-proof backup-data)) PROOF_INTERVAL) ERR_INVALID_PROOF)
    
    (map-set proof-submissions
      { file-hash: file-hash, provider: provider, block-height: stacks-block-height }
      {
        proof-hash: proof-hash,
        is-valid: true,
        verified-at: stacks-block-height
      }
    )
    
    (map-set file-backups
      { file-hash: file-hash, provider: provider }
      (merge backup-data {
        last-proof: stacks-block-height,
        proof-count: (+ (get proof-count backup-data) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (claim-storage-rewards (file-hash (buff 32)))
  (let (
    (provider tx-sender)
    (backup-data (unwrap! (map-get? file-backups { file-hash: file-hash, provider: provider }) ERR_FILE_NOT_FOUND))
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (blocks-stored (- stacks-block-height (get stored-at backup-data)))
    (reward-amount (* blocks-stored REWARD_PER_BLOCK))
    (provider-data (unwrap! (map-get? storage-providers { provider: provider }) ERR_UNAUTHORIZED))
  )
    (asserts! (> (get proof-count backup-data) u0) ERR_INVALID_PROOF)
    (asserts! (< (get rewards-claimed backup-data) reward-amount) ERR_REWARD_ALREADY_CLAIMED)
    
    (try! (as-contract (ft-transfer? filemint-token reward-amount tx-sender provider)))
    
    (map-set file-backups
      { file-hash: file-hash, provider: provider }
      (merge backup-data { rewards-claimed: reward-amount })
    )
    
    (map-set storage-providers
      { provider: provider }
      (merge provider-data {
        rewards-earned: (+ (get rewards-earned provider-data) reward-amount),
        reputation-score: (+ (get reputation-score provider-data) u10)
      })
    )
    
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
    (ok reward-amount)
  )
)

(define-public (mint-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (ft-mint? filemint-token amount recipient)
  )
)

(define-public (withdraw-expired-rewards (file-hash (buff 32)))
  (let (
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (file-owner (get owner file-data))
  )
    (asserts! (is-eq tx-sender file-owner) ERR_UNAUTHORIZED)
    (asserts! (> stacks-block-height (get expires-at file-data)) ERR_BACKUP_EXPIRED)
    
    (try! (as-contract (ft-transfer? filemint-token (get reward-pool file-data) tx-sender file-owner)))
    
    (map-set files
      { file-hash: file-hash }
      (merge file-data { is-active: false, reward-pool: u0 })
    )
    
    (ok (get reward-pool file-data))
  )
)

(define-public (create-file-version (file-hash (buff 32)) (version-hash (buff 32)) (parent-hash (buff 32)) (file-size uint) (change-description (string-ascii 256)))
  (let (
    (version-owner tx-sender)
    (metadata (map-get? version-metadata { file-hash: file-hash }))
    (new-version-number (match metadata
      existing-meta (+ (get latest-version existing-meta) u1)
      u1))
  )
    (asserts! (> file-size u0) ERR_INVALID_FILE)
    (asserts! (<= new-version-number MAX_VERSIONS_PER_FILE) ERR_VERSION_LIMIT_EXCEEDED)
    
    (if (is-some metadata)
      (let ((meta-data (unwrap-panic metadata)))
        (asserts! (is-eq version-owner (get created-by meta-data)) ERR_UNAUTHORIZED)
        
        (map-set version-metadata
          { file-hash: file-hash }
          (merge meta-data {
            latest-version: new-version-number,
            total-versions: (+ (get total-versions meta-data) u1),
            last-updated: stacks-block-height
          })
        )
        
        (map-set version-links
          { file-hash: file-hash, version: (get latest-version meta-data) }
          {
            previous-version: (some (- (get latest-version meta-data) u1)),
            next-version: (some new-version-number)
          }
        )
      )
      (map-set version-metadata
        { file-hash: file-hash }
        {
          latest-version: u1,
          total-versions: u1,
          first-version-hash: version-hash,
          created-by: version-owner,
          last-updated: stacks-block-height
        }
      )
    )
    
    (map-set file-versions
      { file-hash: file-hash, version: new-version-number }
      {
        parent-hash: parent-hash,
        version-hash: version-hash,
        owner: version-owner,
        created-at: stacks-block-height,
        size: file-size,
        is-active: true,
        change-description: change-description
      }
    )
    
    (map-set version-links
      { file-hash: file-hash, version: new-version-number }
      {
        previous-version: (if (> new-version-number u1) (some (- new-version-number u1)) none),
        next-version: none
      }
    )
    
    (var-set total-versions-created (+ (var-get total-versions-created) u1))
    (ok new-version-number)
  )
)

(define-public (delete-file-version (file-hash (buff 32)) (version uint))
  (let (
    (version-data (unwrap! (map-get? file-versions { file-hash: file-hash, version: version }) ERR_VERSION_NOT_FOUND))
    (metadata (unwrap! (map-get? version-metadata { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (version-links-data (unwrap! (map-get? version-links { file-hash: file-hash, version: version }) ERR_VERSION_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner version-data)) ERR_UNAUTHORIZED)
    (asserts! (< version (get latest-version metadata)) ERR_CANNOT_DELETE_LATEST)
    (asserts! (get is-active version-data) ERR_INVALID_VERSION)
    
    (map-set file-versions
      { file-hash: file-hash, version: version }
      (merge version-data { is-active: false })
    )
    
    (match (get previous-version version-links-data)
      prev-version
      (map-set version-links
        { file-hash: file-hash, version: prev-version }
        (merge (unwrap-panic (map-get? version-links { file-hash: file-hash, version: prev-version }))
          { next-version: (get next-version version-links-data) }
        )
      )
      true
    )
    
    (match (get next-version version-links-data)
      next-version
      (map-set version-links
        { file-hash: file-hash, version: next-version }
        (merge (unwrap-panic (map-get? version-links { file-hash: file-hash, version: next-version }))
          { previous-version: (get previous-version version-links-data) }
        )
      )
      true
    )
    
    (ok true)
  )
)

(define-public (restore-file-version (file-hash (buff 32)) (version uint))
  (let (
    (version-data (unwrap! (map-get? file-versions { file-hash: file-hash, version: version }) ERR_VERSION_NOT_FOUND))
    (metadata (unwrap! (map-get? version-metadata { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner version-data)) ERR_UNAUTHORIZED)
    (asserts! (get is-active version-data) ERR_INVALID_VERSION)
    
    (let ((new-version-number (+ (get latest-version metadata) u1)))
      (asserts! (<= new-version-number MAX_VERSIONS_PER_FILE) ERR_VERSION_LIMIT_EXCEEDED)
      
      (map-set version-metadata
        { file-hash: file-hash }
        (merge metadata {
          latest-version: new-version-number,
          total-versions: (+ (get total-versions metadata) u1),
          last-updated: stacks-block-height
        })
      )
      
      (map-set file-versions
        { file-hash: file-hash, version: new-version-number }
        {
          parent-hash: (get version-hash version-data),
          version-hash: (get version-hash version-data),
          owner: tx-sender,
          created-at: stacks-block-height,
          size: (get size version-data),
          is-active: true,
          change-description: "Restored from version"
        }
      )
      
      (map-set version-links
        { file-hash: file-hash, version: (get latest-version metadata) }
        {
          previous-version: (some (- (get latest-version metadata) u1)),
          next-version: (some new-version-number)
        }
      )
      
      (map-set version-links
        { file-hash: file-hash, version: new-version-number }
        {
          previous-version: (some (get latest-version metadata)),
          next-version: none
        }
      )
      
      (var-set total-versions-created (+ (var-get total-versions-created) u1))
      (ok new-version-number)
    )
  )
)

(define-public (cleanup-old-versions (file-hash (buff 32)))
  (let (
    (metadata (unwrap! (map-get? version-metadata { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (total-versions (get total-versions metadata))
    (target-version (- (get latest-version metadata) VERSION_CLEANUP_THRESHOLD))
  )
    (asserts! (is-eq tx-sender (get created-by metadata)) ERR_UNAUTHORIZED)
    (asserts! (> total-versions VERSION_CLEANUP_THRESHOLD) ERR_INVALID_VERSION)
    
    (begin
      (cleanup-versions-at-version file-hash u1 target-version)
      (cleanup-versions-at-version file-hash u2 target-version)
      (cleanup-versions-at-version file-hash u3 target-version)
      (cleanup-versions-at-version file-hash u4 target-version)
      (cleanup-versions-at-version file-hash u5 target-version)
      (ok true)
    )
  )
)

;; read only functions

(define-read-only (get-file-info (file-hash (buff 32)))
  (map-get? files { file-hash: file-hash })
)

(define-read-only (get-storage-provider-info (provider principal))
  (map-get? storage-providers { provider: provider })
)

(define-read-only (get-backup-info (file-hash (buff 32)) (provider principal))
  (map-get? file-backups { file-hash: file-hash, provider: provider })
)

(define-read-only (get-proof-info (file-hash (buff 32)) (provider principal) (block-height-value uint))
  (map-get? proof-submissions { file-hash: file-hash, provider: provider, block-height: block-height-value })
)

(define-read-only (get-token-balance (account principal))
  (ft-get-balance filemint-token account)
)

(define-read-only (get-total-supply)
  (ft-get-supply filemint-token)
)

(define-read-only (get-contract-stats)
  {
    total-files: (var-get total-files-backed-up),
    total-rewards: (var-get total-rewards-distributed),
    contract-balance: (var-get contract-balance),
    total-versions: (var-get total-versions-created)
  }
)

(define-read-only (get-file-version (file-hash (buff 32)) (version uint))
  (map-get? file-versions { file-hash: file-hash, version: version })
)

(define-read-only (get-version-metadata (file-hash (buff 32)))
  (map-get? version-metadata { file-hash: file-hash })
)

(define-read-only (get-version-links (file-hash (buff 32)) (version uint))
  (map-get? version-links { file-hash: file-hash, version: version })
)

(define-read-only (get-file-version-history (file-hash (buff 32)))
  (match (map-get? version-metadata { file-hash: file-hash })
    metadata
    (ok {
      latest-version: (get latest-version metadata),
      total-versions: (get total-versions metadata),
      created-by: (get created-by metadata),
      last-updated: (get last-updated metadata)
    })
    ERR_FILE_NOT_FOUND
  )
)

(define-read-only (get-latest-version (file-hash (buff 32)))
  (match (map-get? version-metadata { file-hash: file-hash })
    metadata
    (map-get? file-versions { file-hash: file-hash, version: (get latest-version metadata) })
    none
  )
)

(define-read-only (calculate-storage-rewards (file-hash (buff 32)) (provider principal))
  (match (map-get? file-backups { file-hash: file-hash, provider: provider })
    backup-data
    (let ((blocks-stored (- stacks-block-height (get stored-at backup-data))))
      (ok (* blocks-stored REWARD_PER_BLOCK))
    )
    ERR_FILE_NOT_FOUND
  )
)

(define-read-only (is-proof-required (file-hash (buff 32)) (provider principal))
  (match (map-get? file-backups { file-hash: file-hash, provider: provider })
    backup-data
    (ok (>= (- stacks-block-height (get last-proof backup-data)) PROOF_INTERVAL))
    ERR_FILE_NOT_FOUND
  )
)

;; private functions

(define-private (is-valid-provider (provider principal))
  (match (map-get? storage-providers { provider: provider })
    provider-data (get is-active provider-data)
    false
  )
)

(define-private (update-reputation (provider principal) (score-change int))
  (match (map-get? storage-providers { provider: provider })
    provider-data
    (map-set storage-providers
      { provider: provider }
      (merge provider-data {
        reputation-score: (if (> score-change 0)
          (+ (get reputation-score provider-data) (to-uint score-change))
          (if (> (get reputation-score provider-data) (to-uint (- score-change)))
            (- (get reputation-score provider-data) (to-uint (- score-change)))
            u0
          )
        )
      })
    )
    false
  )
)

(define-private (cleanup-versions-at-version (file-hash (buff 32)) (version uint) (target-version uint))
  (if (<= version target-version)
    (match (map-get? file-versions { file-hash: file-hash, version: version })
      version-data
      (map-set file-versions
        { file-hash: file-hash, version: version }
        (merge version-data { is-active: false })
      )
      false
    )
    false
  )
)