-- | The programs of the regtests ("Haskoin.Wallet.RegtestUtils"): Bitcoin
-- Core, Bitcoin Cash Node, Valkey and haskoin-store, all from the Nix
-- flake of haskoin-store at one commit, 'storeCommit'.
--
-- Each container of the regtests runs one of these programs, as
-- testbed runs a program of a flake ("Testbed.Container.Flake"). Nix, in a
-- container of its own, fetches the program into a volume of Podman, once
-- for the computer, and each container then runs it from that volume on a
-- small base image. The computer needs Podman, and no Nix.
--
-- The nodes and Valkey are packages of the flake: the very
-- programs that the tests of haskoin-store run. The binary caches that the
-- flake names hold the four programs. Nix may not compile a node or Valkey
-- ('BuildsRefused'): one that no cache holds fails at once, instead of
-- compiling Bitcoin Core for an hour. The store must stay allowed to build:
-- the flake reads its Haskell packages with @callCabal2nix@, whose small
-- derivations Nix builds while it evaluates the flake, and no cache holds
-- them. Nix then fetches the store itself from the cache. A store that the
-- cache lacks is compiled, in half an hour, and its build runs the test
-- suite of haskoin-store: on a busy computer, as in CI, timed tests of that
-- suite fail, and the regtests with them. Hence the commit below.
--
-- One commit pins the four programs, and the lock file of the flake pins
-- what each is built from. The store at that commit is built on the
-- haskoin-core that @stack.yaml@ pins: the two move together.
module Haskoin.Wallet.RegtestPrograms
  ( coreImage,
    cashNodeImage,
    valkeyImage,
    storeImage,
  )
where

import System.Info (arch)
import Testbed.Container (Builds (..), FlakeProgram (..), Image (..), flakeProgram)

-- | The commit of haskoin-store whose flake gives the programs. It must
-- pin the haskoin-core of @stack.yaml@, or a commit of it with the same
-- library: 07e974cb, the release 3.0.0 of the store, pins haskoin-core
-- 4.0.0. The cache of haskoin-store must hold its four programs, as it
-- holds those of a release; a later commit may lack the store there.
--
-- Not every commit will do: from 15cbd158 to eb8ce92f, a store never moves
-- the tip of its fleet from none, so on a new Valkey it answers from no
-- block, and every regtest waits for it in vain.
storeCommit :: String
storeCommit = "07e974cb50fa7d0029b14b6a0414e1d461244d2d"

-- | The flake of haskoin-store at 'storeCommit', as Nix fetches it
storeFlake :: String
storeFlake = "github:jprupp/haskoin-store/" <> storeCommit

-- | @bitcoind@ of Bitcoin Core
coreImage :: Image
coreImage = Flake (cachedProgram "bitcoind" "bin/bitcoind")

-- | @bitcoind@ of Bitcoin Cash Node
cashNodeImage :: Image
cashNodeImage = Flake (cachedProgram "bitcoin-cash-node" "bin/bitcoind")

-- | @valkey-server@
valkeyImage :: Image
valkeyImage = Flake valkeyProgram

-- | The program of 'valkeyImage'
valkeyProgram :: FlakeProgram
valkeyProgram = cachedProgram "valkey" "bin/valkey-server"

-- | @haskoin-store@, the build that haskoin-store releases. Builds stay
-- allowed, for the @callCabal2nix@ steps of the flake (above).
storeImage :: Image
storeImage = Flake (flakeProgram storeFlake (packageAttribute "haskoin-store") "bin/haskoin-store")

-- | A program of the package of the flake given, by its path in the output
-- of the package, which a cache must hold
cachedProgram :: String -> FilePath -> FlakeProgram
cachedProgram package path =
  (flakeProgram storeFlake (packageAttribute package) path)
    { builds = BuildsRefused
    }

-- | The attribute of a package of the flake, for this computer. It starts
-- with a dot, which tells Nix to take it as it is.
packageAttribute :: String -> String
packageAttribute package = ".packages." <> arch <> "-linux." <> package
