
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
(define-constant ERR_ACCESS_DENIED (err u113))
(define-constant ERR_PERMISSION_EXISTS (err u114))
(define-constant ERR_PERMISSION_NOT_FOUND (err u115))
(define-constant ERR_INVALID_PERMISSION_LEVEL (err u116))
(define-constant ERR_CANNOT_REVOKE_OWNER (err u117))
(define-constant ERR_REQUEST_NOT_FOUND (err u118))

(define-constant BACKUP_DURATION u144) ;; ~24 hours in blocks
(define-constant MIN_STAKE_AMOUNT u1000)
(define-constant REWARD_PER_BLOCK u10)
(define-constant PROOF_INTERVAL u72) ;; ~12 hours
(define-constant MAX_VERSIONS_PER_FILE u10)
(define-constant VERSION_CLEANUP_THRESHOLD u5)
(define-constant PERMISSION_READ u1)
(define-constant PERMISSION_WRITE u2)
(define-constant PERMISSION_ADMIN u3)
(define-constant MAX_SHARED_USERS u20)

;; data vars
(define-data-var total-files-backed-up uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var contract-balance uint u0)
(define-data-var total-versions-created uint u0)
(define-data-var total-permissions-granted uint u0)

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

(define-map file-permissions
  { file-hash: (buff 32), user: principal }
  {
    permission-level: uint,
    granted-by: principal,
    granted-at: uint,
    expires-at: (optional uint),
    is-active: bool
  }
)

(define-map shared-files
  { file-hash: (buff 32) }
  {
    owner: principal,
    total-shared-users: uint,
    is-public: bool,
    created-at: uint,
    last-shared: uint
  }
)

(define-map access-requests
  { file-hash: (buff 32), requester: principal }
  {
    requested-at: uint,
    permission-level: uint,
    message: (string-ascii 256),
    is-pending: bool
  }
)

(define-map access-logs
  { file-hash: (buff 32), user: principal, access-time: uint }
  {
    action: (string-ascii 64),
    permission-used: uint,
    success: bool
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

(define-public (grant-file-access (file-hash (buff 32)) (user principal) (permission-level uint) (expires-at (optional uint)))
  (let (
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (existing-permission (map-get? file-permissions { file-hash: file-hash, user: user }))
    (shared-data (map-get? shared-files { file-hash: file-hash }))
  )
    (asserts! (is-eq tx-sender (get owner file-data)) ERR_UNAUTHORIZED)
    (asserts! (and (>= permission-level PERMISSION_READ) (<= permission-level PERMISSION_ADMIN)) ERR_INVALID_PERMISSION_LEVEL)
    (asserts! (is-none existing-permission) ERR_PERMISSION_EXISTS)
    
    (if (is-some shared-data)
      (let ((shared-info (unwrap-panic shared-data)))
        (asserts! (< (get total-shared-users shared-info) MAX_SHARED_USERS) ERR_INVALID_FILE)
        (map-set shared-files
          { file-hash: file-hash }
          (merge shared-info {
            total-shared-users: (+ (get total-shared-users shared-info) u1),
            last-shared: stacks-block-height
          })
        )
      )
      (map-set shared-files
        { file-hash: file-hash }
        {
          owner: (get owner file-data),
          total-shared-users: u1,
          is-public: false,
          created-at: stacks-block-height,
          last-shared: stacks-block-height
        }
      )
    )
    
    (map-set file-permissions
      { file-hash: file-hash, user: user }
      {
        permission-level: permission-level,
        granted-by: tx-sender,
        granted-at: stacks-block-height,
        expires-at: expires-at,
        is-active: true
      }
    )
    
    (var-set total-permissions-granted (+ (var-get total-permissions-granted) u1))
    (ok true)
  )
)

(define-public (revoke-file-access (file-hash (buff 32)) (user principal))
  (let (
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (permission-data (unwrap! (map-get? file-permissions { file-hash: file-hash, user: user }) ERR_PERMISSION_NOT_FOUND))
    (shared-data (unwrap! (map-get? shared-files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner file-data)) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq user (get owner file-data))) ERR_CANNOT_REVOKE_OWNER)
    (asserts! (get is-active permission-data) ERR_PERMISSION_NOT_FOUND)
    
    (map-set file-permissions
      { file-hash: file-hash, user: user }
      (merge permission-data { is-active: false })
    )
    
    (map-set shared-files
      { file-hash: file-hash }
      (merge shared-data {
        total-shared-users: (- (get total-shared-users shared-data) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (request-file-access (file-hash (buff 32)) (permission-level uint) (message (string-ascii 256)))
  (let (
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (existing-request (map-get? access-requests { file-hash: file-hash, requester: tx-sender }))
    (existing-permission (map-get? file-permissions { file-hash: file-hash, user: tx-sender }))
  )
    (asserts! (not (is-eq tx-sender (get owner file-data))) ERR_UNAUTHORIZED)
    (asserts! (and (>= permission-level PERMISSION_READ) (<= permission-level PERMISSION_ADMIN)) ERR_INVALID_PERMISSION_LEVEL)
    (asserts! (is-none existing-request) ERR_PERMISSION_EXISTS)
    (asserts! (is-none existing-permission) ERR_PERMISSION_EXISTS)
    
    (map-set access-requests
      { file-hash: file-hash, requester: tx-sender }
      {
        requested-at: stacks-block-height,
        permission-level: permission-level,
        message: message,
        is-pending: true
      }
    )
    
    (ok true)
  )
)

(define-public (approve-access-request (file-hash (buff 32)) (requester principal) (expires-at (optional uint)))
  (let (
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (request-data (unwrap! (map-get? access-requests { file-hash: file-hash, requester: requester }) ERR_REQUEST_NOT_FOUND))
    (shared-data (map-get? shared-files { file-hash: file-hash }))
  )
    (asserts! (is-eq tx-sender (get owner file-data)) ERR_UNAUTHORIZED)
    (asserts! (get is-pending request-data) ERR_REQUEST_NOT_FOUND)
    
    (map-set access-requests
      { file-hash: file-hash, requester: requester }
      (merge request-data { is-pending: false })
    )
    
    (if (is-some shared-data)
      (let ((shared-info (unwrap-panic shared-data)))
        (map-set shared-files
          { file-hash: file-hash }
          (merge shared-info {
            total-shared-users: (+ (get total-shared-users shared-info) u1),
            last-shared: stacks-block-height
          })
        )
      )
      (map-set shared-files
        { file-hash: file-hash }
        {
          owner: (get owner file-data),
          total-shared-users: u1,
          is-public: false,
          created-at: stacks-block-height,
          last-shared: stacks-block-height
        }
      )
    )
    
    (map-set file-permissions
      { file-hash: file-hash, user: requester }
      {
        permission-level: (get permission-level request-data),
        granted-by: tx-sender,
        granted-at: stacks-block-height,
        expires-at: expires-at,
        is-active: true
      }
    )
    
    (var-set total-permissions-granted (+ (var-get total-permissions-granted) u1))
    (ok true)
  )
)

(define-public (update-permission-level (file-hash (buff 32)) (user principal) (new-permission-level uint))
  (let (
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (permission-data (unwrap! (map-get? file-permissions { file-hash: file-hash, user: user }) ERR_PERMISSION_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner file-data)) ERR_UNAUTHORIZED)
    (asserts! (and (>= new-permission-level PERMISSION_READ) (<= new-permission-level PERMISSION_ADMIN)) ERR_INVALID_PERMISSION_LEVEL)
    (asserts! (get is-active permission-data) ERR_PERMISSION_NOT_FOUND)
    
    (map-set file-permissions
      { file-hash: file-hash, user: user }
      (merge permission-data { permission-level: new-permission-level })
    )
    
    (ok true)
  )
)

(define-public (transfer-file-ownership (file-hash (buff 32)) (new-owner principal))
  (let (
    (file-data (unwrap! (map-get? files { file-hash: file-hash }) ERR_FILE_NOT_FOUND))
    (shared-data (map-get? shared-files { file-hash: file-hash }))
  )
    (asserts! (is-eq tx-sender (get owner file-data)) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq tx-sender new-owner)) ERR_INVALID_FILE)
    
    (map-set files
      { file-hash: file-hash }
      (merge file-data { owner: new-owner })
    )
    
    (match shared-data
      shared-info
      (map-set shared-files
        { file-hash: file-hash }
        (merge shared-info { owner: new-owner })
      )
      true
    )
    
    (ok true)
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
    total-versions: (var-get total-versions-created),
    total-permissions: (var-get total-permissions-granted)
  }
)

(define-read-only (get-file-permissions (file-hash (buff 32)) (user principal))
  (map-get? file-permissions { file-hash: file-hash, user: user })
)

(define-read-only (get-shared-file-info (file-hash (buff 32)))
  (map-get? shared-files { file-hash: file-hash })
)

(define-read-only (get-access-request (file-hash (buff 32)) (requester principal))
  (map-get? access-requests { file-hash: file-hash, requester: requester })
)

(define-read-only (get-access-log (file-hash (buff 32)) (user principal) (access-time uint))
  (map-get? access-logs { file-hash: file-hash, user: user, access-time: access-time })
)

(define-read-only (has-file-access (file-hash (buff 32)) (user principal) (required-permission uint))
  (let (
    (file-data (map-get? files { file-hash: file-hash }))
    (permission-data (map-get? file-permissions { file-hash: file-hash, user: user }))
  )
    (match file-data
      file-info
      (if (is-eq user (get owner file-info))
        (ok true)
        (match permission-data
          permission-info
          (if (and 
                (get is-active permission-info)
                (>= (get permission-level permission-info) required-permission)
                (match (get expires-at permission-info)
                  expiry (< stacks-block-height expiry)
                  true))
            (ok true)
            (ok false))
          (ok false)))
      ERR_FILE_NOT_FOUND)
  )
)

(define-read-only (get-user-shared-files (user principal))
  (ok {
    owned-files: u0,
    shared-files: u0,
    total-permissions: u0
  })
)

(define-read-only (check-permission-expiry (file-hash (buff 32)) (user principal))
  (match (map-get? file-permissions { file-hash: file-hash, user: user })
    permission-data
    (match (get expires-at permission-data)
      expiry
      (ok (> stacks-block-height expiry))
      (ok false))
    ERR_PERMISSION_NOT_FOUND)
)

(define-read-only (get-file-access-summary (file-hash (buff 32)))
  (let (
    (file-data (map-get? files { file-hash: file-hash }))
    (shared-data (map-get? shared-files { file-hash: file-hash }))
  )
    (match file-data
      file-info
      (ok {
        owner: (get owner file-info),
        is-shared: (is-some shared-data),
        total-users: (match shared-data
          shared-info (get total-shared-users shared-info)
          u0),
        is-active: (get is-active file-info)
      })
      ERR_FILE_NOT_FOUND)
  )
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





