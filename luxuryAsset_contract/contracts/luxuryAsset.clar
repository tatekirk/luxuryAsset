;; title: luxuryAsset
;; version: 1.0.0
;; summary: NFT contract for luxury items with provenance tracking and counterfeit validation
;; description: Creates digital twins for luxury items with immutable provenance history
;;              and synthetic counterfeit marker validation

;; traits
(impl-trait 'SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait.nft-trait)

;; token definitions
(define-non-fungible-token luxury-asset uint)

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-exists (err u102))
(define-constant err-token-not-found (err u103))
(define-constant err-listing-not-found (err u104))
(define-constant err-invalid-marker (err u105))
(define-constant err-counterfeit-detected (err u106))
(define-constant err-unauthorized (err u107))

;; data vars
(define-data-var last-token-id uint u0)

;; data maps

;; Store luxury asset metadata
(define-map asset-metadata
    uint
    {
        name: (string-ascii 50),
        brand: (string-ascii 50),
        category: (string-ascii 30),
        serial-number: (string-ascii 50),
        manufacture-date: uint,
        authenticity-hash: (buff 32),
        uri: (string-ascii 256)
    }
)

;; Store provenance chain for each asset
(define-map provenance-chain
    uint
    (list 50 {
        owner: principal,
        timestamp: uint,
        event-type: (string-ascii 20),
        description: (string-ascii 100)
    })
)

;; Store synthetic counterfeit markers
(define-map counterfeit-markers
    uint
    {
        marker-hash: (buff 32),
        verification-count: uint,
        last-verified: uint,
        is-authentic: bool
    }
)

;; Authorized verifiers who can validate authenticity
(define-map authorized-verifiers principal bool)

;; Marketplace listing functionality
(define-map asset-listings
    uint
    {
        seller: principal,
        price: uint,
        active: bool
    }
)

;; public functions

;; Mint a new luxury asset NFT
(define-public (mint-luxury-asset
    (name (string-ascii 50))
    (brand (string-ascii 50))
    (category (string-ascii 30))
    (serial-number (string-ascii 50))
    (manufacture-date uint)
    (authenticity-hash (buff 32))
    (marker-hash (buff 32))
    (uri (string-ascii 256))
    (recipient principal))
    (let
        (
            (token-id (+ (var-get last-token-id) u1))
        )
        ;; Only contract owner or authorized verifiers can mint
        (asserts! (or (is-eq tx-sender contract-owner)
                     (is-authorized-verifier tx-sender)) err-unauthorized)

        ;; Mint the NFT
        (try! (nft-mint? luxury-asset token-id recipient))

        ;; Store metadata
        (map-set asset-metadata token-id {
            name: name,
            brand: brand,
            category: category,
            serial-number: serial-number,
            manufacture-date: manufacture-date,
            authenticity-hash: authenticity-hash,
            uri: uri
        })

        ;; Initialize counterfeit marker
        (map-set counterfeit-markers token-id {
            marker-hash: marker-hash,
            verification-count: u0,
            last-verified: stacks-block-height,
            is-authentic: true
        })

        ;; Initialize provenance chain
        (map-set provenance-chain token-id (list {
            owner: recipient,
            timestamp: stacks-block-height,
            event-type: "MINTED",
            description: "Initial minting and registration"
        }))

        ;; Update last token ID
        (var-set last-token-id token-id)

        (ok token-id)
    )
)

;; Transfer luxury asset with provenance tracking
(define-public (transfer-asset (token-id uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) err-not-token-owner)
        (try! (validate-authenticity token-id))
        (try! (nft-transfer? luxury-asset token-id sender recipient))
        (ok (add-provenance-event token-id recipient "TRANSFER" "Ownership transferred"))
    )
)

;; Verify and update counterfeit marker
(define-public (verify-authenticity (token-id uint) (submitted-marker (buff 32)))
    (let
        (
            (marker-data (unwrap! (map-get? counterfeit-markers token-id) err-token-not-found))
            (stored-marker (get marker-hash marker-data))
        )
        ;; Only authorized verifiers can perform verification
        (asserts! (is-authorized-verifier tx-sender) err-unauthorized)

        ;; Validate the submitted marker matches stored marker
        (asserts! (is-eq submitted-marker stored-marker) err-invalid-marker)

        ;; Update verification count and timestamp
        (map-set counterfeit-markers token-id (merge marker-data {
            verification-count: (+ (get verification-count marker-data) u1),
            last-verified: stacks-block-height
        }))

        (ok (add-provenance-event token-id tx-sender "VERIFIED" "Authenticity verified by authorized verifier"))
    )
)

;; Mark asset as counterfeit
(define-public (flag-counterfeit (token-id uint) (reason (string-ascii 100)))
    (let
        (
            (marker-data (unwrap! (map-get? counterfeit-markers token-id) err-token-not-found))
        )
        ;; Only authorized verifiers can flag counterfeits
        (asserts! (is-authorized-verifier tx-sender) err-unauthorized)

        ;; Mark as not authentic
        (map-set counterfeit-markers token-id (merge marker-data {
            is-authentic: false,
            last-verified: stacks-block-height
        }))

        (ok (add-provenance-event token-id tx-sender "FLAGGED" reason))
    )
)

;; List asset for sale
(define-public (list-asset (token-id uint) (price uint))
    (let
        (
            (owner (unwrap! (nft-get-owner? luxury-asset token-id) err-token-not-found))
        )
        (asserts! (is-eq tx-sender owner) err-not-token-owner)
        (try! (validate-authenticity token-id))

        (map-set asset-listings token-id {
            seller: tx-sender,
            price: price,
            active: true
        })

        (ok (add-provenance-event token-id tx-sender "LISTED" "Asset listed for sale"))
    )
)

;; Unlist asset from sale
(define-public (unlist-asset (token-id uint))
    (let
        (
            (listing (unwrap! (map-get? asset-listings token-id) err-listing-not-found))
        )
        (asserts! (is-eq tx-sender (get seller listing)) err-not-token-owner)

        (map-set asset-listings token-id (merge listing { active: false }))

        (ok (add-provenance-event token-id tx-sender "UNLISTED" "Asset removed from sale"))
    )
)

;; Purchase listed asset
(define-public (purchase-asset (token-id uint))
    (let
        (
            (listing (unwrap! (map-get? asset-listings token-id) err-listing-not-found))
            (seller (get seller listing))
            (price (get price listing))
        )
        (asserts! (get active listing) err-listing-not-found)
        (try! (validate-authenticity token-id))

        ;; Transfer STX payment
        (try! (stx-transfer? price tx-sender seller))

        ;; Transfer NFT
        (try! (nft-transfer? luxury-asset token-id seller tx-sender))

        ;; Deactivate listing
        (map-set asset-listings token-id (merge listing { active: false }))

        ;; Update provenance
        (add-provenance-event token-id tx-sender "PURCHASED" "Asset purchased via marketplace")

        (ok true)
    )
)

;; Add authorized verifier (only contract owner)
(define-public (add-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-verifiers verifier true))
    )
)

;; Remove authorized verifier (only contract owner)
(define-public (remove-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-verifiers verifier false))
    )
)

;; read only functions

;; Get asset metadata
(define-read-only (get-asset-metadata (token-id uint))
    (ok (map-get? asset-metadata token-id))
)

;; Get complete provenance chain
(define-read-only (get-provenance-chain (token-id uint))
    (ok (map-get? provenance-chain token-id))
)

;; Get counterfeit marker information
(define-read-only (get-marker-info (token-id uint))
    (ok (map-get? counterfeit-markers token-id))
)

;; Get listing information
(define-read-only (get-listing (token-id uint))
    (ok (map-get? asset-listings token-id))
)

;; Check if asset is authentic
(define-read-only (is-authentic (token-id uint))
    (match (map-get? counterfeit-markers token-id)
        marker (ok (get is-authentic marker))
        (ok false)
    )
)

;; Check if principal is authorized verifier
(define-read-only (is-authorized-verifier (verifier principal))
    (default-to false (map-get? authorized-verifiers verifier))
)

;; Get last token ID
(define-read-only (get-last-token-id)
    (ok (var-get last-token-id))
)

;; Get token owner
(define-read-only (get-owner (token-id uint))
    (ok (nft-get-owner? luxury-asset token-id))
)

;; Get token URI
(define-read-only (get-token-uri (token-id uint))
    (ok (some (get uri (default-to
        { name: "", brand: "", category: "", serial-number: "",
          manufacture-date: u0, authenticity-hash: 0x00, uri: "" }
        (map-get? asset-metadata token-id)))))
)

;; NFT trait required functions
(define-read-only (get-last-token-id-trait)
    (ok (var-get last-token-id))
)

(define-read-only (get-token-uri-trait (token-id uint))
    (ok (some (get uri (default-to
        { name: "", brand: "", category: "", serial-number: "",
          manufacture-date: u0, authenticity-hash: 0x00, uri: "" }
        (map-get? asset-metadata token-id)))))
)

(define-read-only (get-owner-trait (token-id uint))
    (ok (nft-get-owner? luxury-asset token-id))
)

;; private functions

;; Validate asset authenticity before transfer
(define-private (validate-authenticity (token-id uint))
    (let
        (
            (marker-data (unwrap! (map-get? counterfeit-markers token-id) err-token-not-found))
        )
        (asserts! (get is-authentic marker-data) err-counterfeit-detected)
        (ok true)
    )
)

;; Add event to provenance chain
(define-private (add-provenance-event
    (token-id uint)
    (owner principal)
    (event-type (string-ascii 20))
    (description (string-ascii 100)))
    (let
        (
            (current-chain (default-to (list) (map-get? provenance-chain token-id)))
            (new-event {
                owner: owner,
                timestamp: stacks-block-height,
                event-type: event-type,
                description: description
            })
        )
        (map-set provenance-chain token-id (unwrap-panic (as-max-len? (append current-chain new-event) u50)))
        true
    )
)
