;; Pinned channels for the development environment and CI.
;;
;; This pins Guix and the cross-channel dependencies together so the dev
;; shell and builds do not depend on the channels currently installed in
;; the user's profile.  Update the commits with `guix describe -f channels'
;; after a known-good `guix pull'.

(list (channel
       (name 'guix)
       (url "https://codeberg.org/guix/guix.git")
       (branch "master")
       (commit "9674c38836dc5a6aea834e2024a03390494b7661")
       (introduction
        (make-channel-introduction
         "9edb3f66fd807b096b48283debdcddccfea34bad"
         (openpgp-fingerprint
          "BBB0 2DDF 2CEA F6A8 0D1D  E643 A2A0 6DF2 A33A 54FA"))))
      (channel
       (name 'nonguix)
       (url "https://gitlab.com/nonguix/nonguix")
       (branch "master")
       (commit "7dfd201545cf44b9ded61d04a2b3f27b768a39c4")
       (introduction
        (make-channel-introduction
         "897c1a470da759236cc11798f4e0a5f7d4d59fbc"
         (openpgp-fingerprint
          "2A39 3FFF 68F4 EF7A 3D29  12AF 6F51 20A0 22FB B2D5"))))
      (channel
       (name 'asahi)
       (url "https://codeberg.org/asahi-guix/channel")
       (branch "main")
       (commit "bdd85730e1836c03021100a1d6f63a656dc21659")
       (introduction
        (make-channel-introduction
         "3eeb493b037bea44f225c4314c5556aa25aff36c"
         (openpgp-fingerprint
          "D226 A339 D8DF 4481 5DDE  0CA0 3DDA 5252 7D2A C199"))))
      (channel
       (name 'sops-guix)
       (url "https://github.com/fishinthecalculator/sops-guix.git")
       (branch "main")
       (commit "c3045852cec9e1d4ffa125661789ed22a673cffb")
       (introduction
        (make-channel-introduction
         "0bbaf1fdd25266c7df790f65640aaa01e6d2dbc9"
         (openpgp-fingerprint
          "8D10 60B9 6BB8 292E 829B  7249 AED4 1CC1 93B7 01E2"))))
      (channel
       (name 'r0man-channel)
       (url "https://github.com/r0man/guix-channel")
       (branch "main")
       (commit "5fd62e9db68300c5065193242f076ae42a247fc8")
       (introduction
        (make-channel-introduction
         "8eb7a76af9b51b80f5c01f18639e6360833fc377"
         (openpgp-fingerprint
          "D226 A339 D8DF 4481 5DDE  0CA0 3DDA 5252 7D2A C199")))))
