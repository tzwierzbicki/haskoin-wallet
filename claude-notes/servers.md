# The server of each network

The keys `host-NET` of `config.toml`, a network without a server, what
`sync` and `recover` do with a server that fails its first question, and the
tests of all this. The memory `host-per-network` has the decisions.

## Where things are

- The address of a network is `networkHost cfg net` (`Config.hs`): `Nothing`
  for the word `none` and for a key the file does not have, the address of
  the indexer for `local` (`indexerAddress`). `networkServer` keeps the word:
  `LocalIndexer` or `ServerAt`. No network has a server by default. `publicHost` is what the setup (`askChoices`) and the
  commented lines of `newConfigFile` propose, and no default of `def`.
- `webStores` (`Store.hs`) gives a network without a server a store that
  fails every question with `noServer`, so a command on one network needs no
  check of its own. `servedNetworks` sorts networks into up, down and none.
- The health question of `webStore` checks the network of the store, then
  `storeRefusal` (`Store.hs`): a store not well, whose mempool check hw cannot
  read, or whose mempool is not synced. A store of `webStores` asks it before its first answer and once
  in a run (`checkedOnce`): a new command needs no check of its own. Call
  `checkHealth` only where the moment matters, as before a mnemonic.
- A message names the address as the file has it, with its path: `The store
  at http://localhost:3000/btc/`.
- Calls go through `Haskoin.Store.Api.Client` of haskoin-core, on warpy: one
  client per network and address (`Connections`). `callFailure` puts warpy's
  `Failure` in words; warpy passes the HTTP library's names, as
  "NoResponseDataReceived" (`unansweredReason`). `answerLimit` (64 MiB) is the
  `maxAnswer` of the client: warpy's own bound is 512 MiB.
- A list endpoint answers a `Stream` (warpy's `Warpy.Stream`): `webStore` reads
  it whole with `callList` (`storeStrict`), a single value with `call`.
- A failing check is told from its data (`failingReasons`), in the store's
  text only for a kind hw does not know. A check haskoin-core cannot read is
  an `OtherDetail` with the name of its kind: no reader fails.
- `mempoolLoading` refuses a mempool check that is not `primed`, `restoring`
  or `dirty`, and takes one that is only not `synced` (one refused
  transaction keeps it so until the next block).
- The haskoin-core pin is the one of the haskoin-store commit of the
  regtests (`storeCommit`, `RegtestPrograms.hs`): move both together.
- A server that cannot be reached is not asked again for its other networks.
  "The same server" is the scheme, the name and the port (`serverOf`).

## Tests

- A test home (`useStore`) names `URL/NET/` for each network. The fake store
  has each network under its name, and names it in its health answer. For the
  other networks, `withChainServing` writes `none`, `withChainMissing` answers
  404, and `withChainDownOn` answers 502.
- A configuration of `def`, or a file a test writes by hand, has no server.
  A message that names the store then reads "The store at none": give the
  network a server with `withNetworkHost`, or take `storesAt` (`TestUtils.hs`).
- Regtest: `withHomeOn` names the store of the pod for btcreg and bchreg,
  each its own URL, and `none` for the six others. `storeOf chains chain` is the address
  that a message names.
- A test of one question against `withServerAnswering` takes
  `uncheckedWebStores`: with `webStores`, the one text is read as a health
  answer first. `misnameStore` gives a home a store that fails the check.
- A sending that no sync saw (`withChainAwayAfterSending`, `payUnseen`): the
  server fails the first question about the best block after a transaction
  (`awayOnce`), since the sync after a sending asks no health again.
- A health answer of your own: `withServerAnswering` with its JSON, which
  answers every question (`StoreSpec`, `Workflow/CommandLineSpec`). The fake
  store reports no mempool, which is taken. `waitSynced` of `RegtestUtils.hs`
  waits for a loading mempool too.
