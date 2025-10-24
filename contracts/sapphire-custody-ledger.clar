;; sapphire-custody-ledger

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_ITEM_ABSENT (err u301))
(define-constant ERR_ITEM_DUPLICATE (err u302))
(define-constant ERR_NAME_INVALID (err u303))
(define-constant ERR_DIMENSION_INVALID (err u304))
(define-constant ERR_PERMISSION_DENIED (err u305))
(define-constant ERR_LOCATION_INVALID (err u306))
(define-constant ERR_ACTION_FORBIDDEN (err u307))
(define-constant ERR_NO_ACCESS (err u308))
(define-constant ERR_TOKEN_INVALID (err u309))
(define-constant ERR_ADDRESS_INVALID (err u310))
(define-constant ERR_BOOKMARK_EXISTS (err u311))
(define-constant ERR_BOOKMARK_ABSENT (err u312))

(define-data-var registry-sequence-number uint u0)

(define-map digital-asset-vault
  { item-identifier: uint }
  {
    asset-title: (string-ascii 64),
    owner-address: principal,
    mass-value: uint,
    registration-height: uint,
    origin-sector: (string-ascii 32),
    metadata-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

(define-map owner-bookmark-database
  { owner-wallet: principal, item-identifier: uint }
  {
    bookmark-timestamp: uint,
    last-updated-height: uint
  }
)

(define-map permission-control-matrix
  { item-identifier: uint, accessor-wallet: principal }
  { 
    has-access-rights: bool,
    granted-by-principal: principal,
    grant-block-number: uint
  }
)

(define-read-only (verify-bookmark-exists (item-identifier uint) (owner-wallet principal))
  (is-some (map-get? owner-bookmark-database { owner-wallet: owner-wallet, item-identifier: item-identifier }))
)

(define-read-only (fetch-mass-property (item-identifier uint))
  (default-to u0 
    (get mass-value 
      (map-get? digital-asset-vault { item-identifier: item-identifier })
    )
  )
)

(define-private (check-item-presence (item-identifier uint))
  (is-some (map-get? digital-asset-vault { item-identifier: item-identifier }))
)

(define-private (confirm-ownership-rights (item-identifier uint) (caller-address principal))
  (match (map-get? digital-asset-vault { item-identifier: item-identifier })
    vault-entry (is-eq (get owner-address vault-entry) caller-address)
    false
  )
)

(define-private (validate-principal-address (target-wallet principal))
  (not (is-eq target-wallet 'ST000000000000000000002AMW42H))
)

(define-private (check-access-permission (item-identifier uint) (accessor-address principal))
  (match (map-get? permission-control-matrix { item-identifier: item-identifier, accessor-wallet: accessor-address })
    access-record (get has-access-rights access-record)
    false
  )
)

(define-private (verify-tag-format (tag-string (string-ascii 32)))
  (and 
    (> (len tag-string) u0)
    (< (len tag-string) u33)
  )
)

(define-private (validate-tag-array (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter verify-tag-format tag-list)) (len tag-list))
  )
)

(define-read-only (get-bookmark-state (item-identifier uint))
  (ok (verify-bookmark-exists item-identifier tx-sender))
)

(define-read-only (validate-access-rights (item-identifier uint) (accessor-address principal))
  (ok (check-access-permission item-identifier accessor-address))
)

(define-public (register-new-asset (title (string-ascii 64)) (mass uint) (sector (string-ascii 32)) 
                                   (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get registry-sequence-number) u1))
    )
    (asserts! (> (len title) u0) ERR_NAME_INVALID)
    (asserts! (< (len title) u65) ERR_NAME_INVALID)
    (asserts! (> mass u0) ERR_DIMENSION_INVALID)
    (asserts! (< mass u1000000000) ERR_DIMENSION_INVALID)
    (asserts! (> (len sector) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len sector) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len description) u0) ERR_NAME_INVALID)
    (asserts! (< (len description) u129) ERR_NAME_INVALID)
    (asserts! (validate-tag-array tags) ERR_NAME_INVALID)

    (map-insert digital-asset-vault
      { item-identifier: new-id }
      {
        asset-title: title,
        owner-address: tx-sender,
        mass-value: mass,
        registration-height: block-height,
        origin-sector: sector,
        metadata-description: description,
        classification-tags: tags
      }
    )

    (map-insert permission-control-matrix
      { item-identifier: new-id, accessor-wallet: tx-sender }
      { 
        has-access-rights: true,
        granted-by-principal: tx-sender,
        grant-block-number: block-height
      }
    )
    (var-set registry-sequence-number new-id)
    (ok new-id)
  )
)

(define-public (add-to-bookmarks (item-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (check-access-permission item-identifier tx-sender) ERR_NO_ACCESS)
    (asserts! (not (verify-bookmark-exists item-identifier tx-sender)) ERR_BOOKMARK_EXISTS)

    (map-insert owner-bookmark-database
      { owner-wallet: tx-sender, item-identifier: item-identifier }
      {
        bookmark-timestamp: block-height,
        last-updated-height: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-bookmarks (item-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (verify-bookmark-exists item-identifier tx-sender) ERR_BOOKMARK_ABSENT)

    (map-delete owner-bookmark-database { owner-wallet: tx-sender, item-identifier: item-identifier })
    (ok true)
  )
)

(define-public (grant-access-permission (item-identifier uint) (target-wallet principal))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (confirm-ownership-rights item-identifier tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq target-wallet tx-sender)) ERR_TOKEN_INVALID)

    (map-set permission-control-matrix
      { item-identifier: item-identifier, accessor-wallet: target-wallet }
      { 
        has-access-rights: true,
        granted-by-principal: tx-sender,
        grant-block-number: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-access-permission (item-identifier uint) (target-wallet principal))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
      (access-record (unwrap! (map-get? permission-control-matrix { item-identifier: item-identifier, accessor-wallet: target-wallet }) ERR_PERMISSION_DENIED))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (confirm-ownership-rights item-identifier tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq target-wallet tx-sender)) ERR_TOKEN_INVALID)

    (map-delete permission-control-matrix { item-identifier: item-identifier, accessor-wallet: target-wallet })
    (if (verify-bookmark-exists item-identifier target-wallet)
      (map-delete owner-bookmark-database { owner-wallet: target-wallet, item-identifier: item-identifier })
      true
    )
    (ok true)
  )
)

(define-public (transfer-ownership (item-identifier uint) (new-owner principal))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (confirm-ownership-rights item-identifier tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_TOKEN_INVALID)
    (asserts! (validate-principal-address new-owner) ERR_ADDRESS_INVALID)

    (map-set digital-asset-vault
      { item-identifier: item-identifier }
      (merge vault-entry { owner-address: new-owner })
    )

    (map-set permission-control-matrix
      { item-identifier: item-identifier, accessor-wallet: new-owner }
      {
        has-access-rights: true,
        granted-by-principal: tx-sender,
        grant-block-number: block-height
      }
    )
    (ok true)
  )
)

(define-public (update-asset-metadata (item-identifier uint) (new-title (string-ascii 64)) (new-mass uint) 
                                      (new-sector (string-ascii 32)) (new-description (string-ascii 128)) 
                                      (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (is-eq (get owner-address vault-entry) tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len new-title) u0) ERR_NAME_INVALID)
    (asserts! (< (len new-title) u65) ERR_NAME_INVALID)
    (asserts! (> new-mass u0) ERR_DIMENSION_INVALID)
    (asserts! (< new-mass u1000000000) ERR_DIMENSION_INVALID)
    (asserts! (> (len new-sector) u0) ERR_LOCATION_INVALID)
    (asserts! (< (len new-sector) u33) ERR_LOCATION_INVALID)
    (asserts! (> (len new-description) u0) ERR_NAME_INVALID)
    (asserts! (< (len new-description) u129) ERR_NAME_INVALID)
    (asserts! (validate-tag-array new-tags) ERR_NAME_INVALID)

    (map-set digital-asset-vault
      { item-identifier: item-identifier }
      (merge vault-entry { 
        asset-title: new-title, 
        mass-value: new-mass, 
        origin-sector: new-sector, 
        metadata-description: new-description, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

(define-public (delete-asset-record (item-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (is-eq (get owner-address vault-entry) tx-sender) ERR_PERMISSION_DENIED)

    (map-delete digital-asset-vault { item-identifier: item-identifier })
    (ok true)
  )
)

(define-public (authenticate-operation (item-identifier uint) (verification-token uint) (operation-label (string-ascii 32)))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
      (access-record (unwrap! (map-get? permission-control-matrix { item-identifier: item-identifier, accessor-wallet: tx-sender }) ERR_NO_ACCESS))
      (hash-result (+ item-identifier block-height (get mass-value vault-entry)))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (check-access-permission item-identifier tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len operation-label) u0) ERR_NAME_INVALID)
    (asserts! (< (len operation-label) u33) ERR_NAME_INVALID)
    (asserts! (> verification-token u0) ERR_TOKEN_INVALID)

    (asserts! (is-eq (mod hash-result u1000) (mod verification-token u1000)) ERR_TOKEN_INVALID)

    (map-set permission-control-matrix
      { item-identifier: item-identifier, accessor-wallet: tx-sender }
      (merge access-record { grant-block-number: block-height })
    )

    (ok hash-result)
  )
)

(define-public (log-access-event (item-identifier uint) (event-category (string-ascii 32)) (event-notes (string-ascii 96)))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (check-access-permission item-identifier tx-sender) ERR_NO_ACCESS)
    (asserts! (> (len event-category) u0) ERR_NAME_INVALID)
    (asserts! (< (len event-category) u33) ERR_NAME_INVALID)
    (asserts! (> (len event-notes) u0) ERR_NAME_INVALID)
    (asserts! (< (len event-notes) u97) ERR_NAME_INVALID)

    (map-set permission-control-matrix
      { item-identifier: item-identifier, accessor-wallet: tx-sender }
      { 
        has-access-rights: true,
        granted-by-principal: tx-sender,
        grant-block-number: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (validate-asset-integrity (item-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
      (owner-access (map-get? permission-control-matrix { item-identifier: item-identifier, accessor-wallet: (get owner-address vault-entry) }))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (confirm-ownership-rights item-identifier tx-sender) ERR_PERMISSION_DENIED)

    (asserts! (is-some owner-access) ERR_NO_ACCESS)
    (asserts! (and (> (len (get asset-title vault-entry)) u0) (< (len (get asset-title vault-entry)) u65)) ERR_NAME_INVALID)
    (asserts! (and (> (get mass-value vault-entry) u0) (< (get mass-value vault-entry) u1000000000)) ERR_DIMENSION_INVALID)
    (asserts! (and (> (len (get origin-sector vault-entry)) u0) (< (len (get origin-sector vault-entry)) u33)) ERR_LOCATION_INVALID)
    (asserts! (and (> (len (get metadata-description vault-entry)) u0) (< (len (get metadata-description vault-entry)) u129)) ERR_NAME_INVALID)
    (asserts! (validate-tag-array (get classification-tags vault-entry)) ERR_NAME_INVALID)

    (ok true)
  )
)

(define-public (emergency-ownership-override (item-identifier uint) (override-owner principal) (justification-text (string-ascii 64)))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_PERMISSION_DENIED)
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (validate-principal-address override-owner) ERR_ADDRESS_INVALID)
    (asserts! (> (len justification-text) u0) ERR_NAME_INVALID)
    (asserts! (< (len justification-text) u65) ERR_NAME_INVALID)
    (asserts! (not (is-eq override-owner (get owner-address vault-entry))) ERR_TOKEN_INVALID)

    (map-set digital-asset-vault
      { item-identifier: item-identifier }
      (merge vault-entry { owner-address: override-owner })
    )

    (map-set permission-control-matrix
      { item-identifier: item-identifier, accessor-wallet: override-owner }
      {
        has-access-rights: true,
        granted-by-principal: CONTRACT_OWNER,
        grant-block-number: block-height
      }
    )
    (ok true)
  )
)

(define-public (reset-all-permissions (item-identifier uint))
  (let
    (
      (vault-entry (unwrap! (map-get? digital-asset-vault { item-identifier: item-identifier }) ERR_ITEM_ABSENT))
    )
    (asserts! (check-item-presence item-identifier) ERR_ITEM_ABSENT)
    (asserts! (confirm-ownership-rights item-identifier tx-sender) ERR_PERMISSION_DENIED)

    (map-set permission-control-matrix
      { item-identifier: item-identifier, accessor-wallet: tx-sender }
      { 
        has-access-rights: true,
        granted-by-principal: tx-sender,
        grant-block-number: block-height
      }
    )
    (ok true)
  )
)

