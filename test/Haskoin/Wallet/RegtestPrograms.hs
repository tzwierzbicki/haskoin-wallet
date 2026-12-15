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
-- The nodes and Valkey are the @test-programs@ of the flake: the very
-- programs that the tests of haskoin-store run. The binary caches that the
-- flake names hold them, so Nix may not compile them ('BuildsRefused'): a
-- program that no cache holds fails at once, instead of compiling Bitcoin
-- Core for an hour. The store may be compiled: the cache of haskoin-store
-- may lack the store of the commit, and some of its libraries, and Nix
-- then compiles them on the first run of a computer, in up to half an
-- hour.
--
-- One commit pins the four programs, and the lock file of the flake pins
-- what each is built from. The store at that commit is built on the
-- haskoin-core that @stack.yaml@ pins: the two move together.
module Haskoin.Wallet.RegtestPrograms
  ( coreImage,
    cashNodeImage,
    valkeyImage,
    valkeyProgram,
    storeImage,
  )
where

import System.Info (arch)
import Testbed.Container (Builds (..), FlakeProgram (..), Image (..), flakeProgram)

-- | The commit of haskoin-store whose flake gives the programs. It must
-- pin the haskoin-core of @stack.yaml@, or a commit of it with the same
-- library: cc09fef9 pins 69feb02f, whose library is that of 4801127a.
--
-- Not every commit will do: from 15cbd158 to eb8ce92f, a store never moves
-- the tip of its fleet from none, so on a new Valkey it answers from no
-- block, and every regtest waits for it in vain.
storeCommit :: String
storeCommit = "cc09fef939b8731e837f8e769b5115e05dde3f45"

-- | The flake of haskoin-store at 'storeCommit', as Nix fetches it
storeFlake :: String
storeFlake = "github:jprupp/haskoin-store/" <> storeCommit

-- | @bitcoind@ of Bitcoin Core
coreImage :: Image
coreImage = Flake (testProgram "bitcoind" "bin/bitcoind")

-- | @bitcoind@ of Bitcoin Cash Node
cashNodeImage :: Image
cashNodeImage = Flake (testProgram "bitcoin-cash-node" "bin/bitcoind")

-- | @valkey-server@
valkeyImage :: Image
valkeyImage = Flake valkeyProgram

-- | The program of 'valkeyImage', whose folder also holds @valkey-cli@
valkeyProgram :: FlakeProgram
valkeyProgram = testProgram "valkey" "bin/valkey-server"

-- | @haskoin-store@, the package of the flake: the build that haskoin-store
-- releases
storeImage :: Image
storeImage = Flake (flakeProgram storeFlake "haskoin-store" "bin/haskoin-store")

-- | A program of the attribute of @test-programs@ given, by its path in the
-- output of the attribute, which a cache must hold. The attribute starts
-- with a dot, which tells Nix to take it as it is.
testProgram :: String -> FilePath -> FlakeProgram
testProgram attribute path =
  (flakeProgram storeFlake (".legacyPackages." <> arch <> "-linux.test-programs." <> attribute) path)
    { builds = BuildsRefused
    }
