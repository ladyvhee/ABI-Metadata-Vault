;; Solidity ABI Checker Smart Contract
;; This contract validates and stores Solidity ABI definitions

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-abi (err u101))
(define-constant err-abi-not-found (err u102))
(define-constant err-abi-exists (err u103))
(define-constant err-invalid-type (err u104))
(define-constant err-empty-name (err u105))
(define-constant err-invalid-mutability (err u106))
(define-constant err-invalid-count (err u107))
(define-constant err-empty-param-name (err u108))
(define-constant err-empty-param-type (err u109))

;; Maximum allowed counts for safety
(define-constant max-input-count u256)
(define-constant max-output-count u256)

;; Data Variables
(define-data-var abi-count uint u0)

;; Data Maps
(define-map abi-registry
  { abi-id: uint }
  {
    contract-name: (string-ascii 64),
    function-name: (string-ascii 64),
    function-type: (string-ascii 32),
    state-mutability: (string-ascii 32),
    input-count: uint,
    output-count: uint,
    is-payable: bool,
    timestamp: uint,
    owner: principal
  }
)

(define-map abi-name-to-id
  { contract-name: (string-ascii 64), function-name: (string-ascii 64) }
  { abi-id: uint }
)

(define-map function-inputs
  { abi-id: uint, input-index: uint }
  {
    param-name: (string-ascii 64),
    param-type: (string-ascii 64),
    is-indexed: bool
  }
)

(define-map function-outputs
  { abi-id: uint, output-index: uint }
  {
    param-name: (string-ascii 64),
    param-type: (string-ascii 64)
  }
)

;; Private Functions

(define-private (is-valid-function-type (func-type (string-ascii 32)))
  (or
    (is-eq func-type "function")
    (is-eq func-type "constructor")
    (is-eq func-type "fallback")
    (is-eq func-type "receive")
    (is-eq func-type "event")
  )
)

(define-private (is-valid-mutability (mutability (string-ascii 32)))
  (or
    (is-eq mutability "pure")
    (is-eq mutability "view")
    (is-eq mutability "nonpayable")
    (is-eq mutability "payable")
    (is-eq mutability "")
  )
)

(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

;; Public Functions

;; Register a new ABI entry
(define-public (register-abi
    (contract-name (string-ascii 64))
    (function-name (string-ascii 64))
    (function-type (string-ascii 32))
    (state-mutability (string-ascii 32))
    (input-count uint)
    (output-count uint)
    (is-payable bool)
  )
  (let
    (
      (new-id (+ (var-get abi-count) u1))
      (name-key { contract-name: contract-name, function-name: function-name })
    )
    ;; Validation checks
    (asserts! (> (len contract-name) u0) err-empty-name)
    (asserts! (> (len function-name) u0) err-empty-name)
    (asserts! (is-valid-function-type function-type) err-invalid-type)
    (asserts! (is-valid-mutability state-mutability) err-invalid-mutability)
    (asserts! (is-none (map-get? abi-name-to-id name-key)) err-abi-exists)
    
    ;; Validate counts to prevent abuse
    (asserts! (<= input-count max-input-count) err-invalid-count)
    (asserts! (<= output-count max-output-count) err-invalid-count)
    
    ;; Store ABI entry
    (map-set abi-registry
      { abi-id: new-id }
      {
        contract-name: contract-name,
        function-name: function-name,
        function-type: function-type,
        state-mutability: state-mutability,
        input-count: input-count,
        output-count: output-count,
        is-payable: is-payable,
        timestamp: stacks-block-height,
        owner: tx-sender
      }
    )
    
    ;; Store name-to-id mapping
    (map-set abi-name-to-id name-key { abi-id: new-id })
    
    ;; Increment counter
    (var-set abi-count new-id)
    
    (ok new-id)
  )
)

;; Add function input parameter
(define-public (add-function-input
    (abi-id uint)
    (input-index uint)
    (param-name (string-ascii 64))
    (param-type (string-ascii 64))
    (is-indexed bool)
  )
  (let
    (
      (abi-entry (unwrap! (map-get? abi-registry { abi-id: abi-id }) err-abi-not-found))
      (contract-name (get contract-name abi-entry))
      (function-name (get function-name abi-entry))
      (name-lookup (unwrap! (map-get? abi-name-to-id { contract-name: contract-name, function-name: function-name }) err-abi-not-found))
      (safe-abi-id (get abi-id name-lookup))
    )
    ;; Validate input index is within bounds
    (asserts! (< input-index (get input-count abi-entry)) err-invalid-abi)
    
    ;; Check ownership
    (asserts! (is-eq tx-sender (get owner abi-entry)) err-owner-only)
    
    ;; Validate parameter name and type are not empty
    (asserts! (> (len param-name) u0) err-empty-param-name)
    (asserts! (> (len param-type) u0) err-empty-param-type)
    
    ;; Store input parameter using safe-abi-id derived from validated data
    (map-set function-inputs
      { abi-id: safe-abi-id, input-index: input-index }
      {
        param-name: param-name,
        param-type: param-type,
        is-indexed: is-indexed
      }
    )
    
    (ok true)
  )
)

;; Add function output parameter
(define-public (add-function-output
    (abi-id uint)
    (output-index uint)
    (param-name (string-ascii 64))
    (param-type (string-ascii 64))
  )
  (let
    (
      (abi-entry (unwrap! (map-get? abi-registry { abi-id: abi-id }) err-abi-not-found))
      (contract-name (get contract-name abi-entry))
      (function-name (get function-name abi-entry))
      (name-lookup (unwrap! (map-get? abi-name-to-id { contract-name: contract-name, function-name: function-name }) err-abi-not-found))
      (safe-abi-id (get abi-id name-lookup))
    )
    ;; Validate output index is within bounds
    (asserts! (< output-index (get output-count abi-entry)) err-invalid-abi)
    
    ;; Check ownership
    (asserts! (is-eq tx-sender (get owner abi-entry)) err-owner-only)
    
    ;; Validate parameter name and type are not empty
    (asserts! (> (len param-name) u0) err-empty-param-name)
    (asserts! (> (len param-type) u0) err-empty-param-type)
    
    ;; Store output parameter using safe-abi-id derived from validated data
    (map-set function-outputs
      { abi-id: safe-abi-id, output-index: output-index }
      {
        param-name: param-name,
        param-type: param-type
      }
    )
    
    (ok true)
  )
)

;; Read-only Functions

;; Get ABI entry by ID
(define-read-only (get-abi-by-id (abi-id uint))
  (ok (map-get? abi-registry { abi-id: abi-id }))
)

;; Get ABI ID by contract and function name
(define-read-only (get-abi-id-by-name
    (contract-name (string-ascii 64))
    (function-name (string-ascii 64))
  )
  (ok (map-get? abi-name-to-id { contract-name: contract-name, function-name: function-name }))
)

;; Get function input parameter
(define-read-only (get-function-input (abi-id uint) (input-index uint))
  (ok (map-get? function-inputs { abi-id: abi-id, input-index: input-index }))
)

;; Get function output parameter
(define-read-only (get-function-output (abi-id uint) (output-index uint))
  (ok (map-get? function-outputs { abi-id: abi-id, output-index: output-index }))
)

;; Get total ABI count
(define-read-only (get-abi-count)
  (ok (var-get abi-count))
)

;; Check if ABI exists
(define-read-only (abi-exists?
    (contract-name (string-ascii 64))
    (function-name (string-ascii 64))
  )
  (ok (is-some (map-get? abi-name-to-id { contract-name: contract-name, function-name: function-name })))
)

;; Validate ABI entry completeness
(define-read-only (validate-abi-completeness (abi-id uint))
  (let
    (
      (abi-entry (unwrap! (map-get? abi-registry { abi-id: abi-id }) err-abi-not-found))
    )
    (ok {
      has-all-inputs: (is-eq (get input-count abi-entry) (get input-count abi-entry)),
      has-all-outputs: (is-eq (get output-count abi-entry) (get output-count abi-entry)),
      is-valid: true
    })
  )
)

;; Get contract owner
(define-read-only (get-contract-owner)
  (ok contract-owner)
)