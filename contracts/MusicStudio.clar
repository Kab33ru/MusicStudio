;; MusicStudio: Decentralized Music Production Platform
;; Version: 1.0.0

(define-constant ERR-UNAUTHORIZED-ACCESS (err u1))
(define-constant ERR-TRACK-NOT-EXISTS (err u2))
(define-constant ERR-ALREADY-RELEASED (err u3))
(define-constant ERR-INVALID-STATE (err u4))
(define-constant ERR-INVALID-ROYALTY (err u5))
(define-constant ERR-INVALID-GENRE (err u6))
(define-constant ERR-INVALID-QUALITY-LEVEL (err u7))
(define-constant ERR-INVALID-TRACK-NAME (err u8))
(define-constant ERR-INVALID-METADATA (err u9))

(define-constant MIN-ROYALTY u5)

(define-data-var next-track-id uint u1)

(define-map music-tracks
    uint
    {
        producer: principal,
        track-name: (string-utf8 50),
        metadata: (string-utf8 200),
        genre: (string-utf8 15),
        quality-level: (string-utf8 10),
        release-status: (string-utf8 15),
        royalty-percentage: uint
    }
)

(define-private (validate-genre (genre (string-utf8 15)))
    (or 
        (is-eq genre u"Electronic")
        (is-eq genre u"Hip-Hop")
        (is-eq genre u"Jazz")
        (is-eq genre u"Rock")
        (is-eq genre u"Classical")
        (is-eq genre u"Ambient")
    )
)

(define-private (validate-quality-level (quality-level (string-utf8 10)))
    (or 
        (is-eq quality-level u"Standard")
        (is-eq quality-level u"High")
        (is-eq quality-level u"Lossless")
        (is-eq quality-level u"Master")
        (is-eq quality-level u"Mastered")
    )
)

(define-private (validate-text-content (text (string-utf8 200)) (min-length uint) (max-length uint))
    (let 
        (
            (text-length (len text))
        )
        (and 
            (>= text-length min-length)
            (<= text-length max-length)
        )
    )
)

(define-public (release-track 
    (track-name (string-utf8 50))
    (metadata (string-utf8 200))
    (genre (string-utf8 15))
    (quality-level (string-utf8 10))
    (royalty-percentage uint)
)
    (let
        (
            (track-id (var-get next-track-id))
        )
        (asserts! (validate-text-content track-name u3 u50) ERR-INVALID-TRACK-NAME)
        (asserts! (validate-text-content metadata u10 u200) ERR-INVALID-METADATA)
        (asserts! (>= royalty-percentage MIN-ROYALTY) ERR-INVALID-ROYALTY)
        (asserts! (validate-genre genre) ERR-INVALID-GENRE)
        (asserts! (validate-quality-level quality-level) ERR-INVALID-QUALITY-LEVEL)
        
        (map-set music-tracks track-id {
            producer: tx-sender,
            track-name: track-name,
            metadata: metadata,
            genre: genre,
            quality-level: quality-level,
            release-status: u"released",
            royalty-percentage: royalty-percentage
        })
        (var-set next-track-id (+ track-id u1))
        (ok track-id)
    )
)

(define-public (withdraw-track (track-id uint))
    (let
        (
            (track (unwrap! (map-get? music-tracks track-id) ERR-TRACK-NOT-EXISTS))
        )
        (asserts! (is-eq tx-sender (get producer track)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get release-status track) u"released") ERR-INVALID-STATE)
        (ok (map-set music-tracks track-id (merge track { release-status: u"withdrawn" })))
    )
)

(define-read-only (get-track (track-id uint))
    (ok (map-get? music-tracks track-id))
)

(define-read-only (get-producer (track-id uint))
    (ok (get producer (unwrap! (map-get? music-tracks track-id) ERR-TRACK-NOT-EXISTS)))
)