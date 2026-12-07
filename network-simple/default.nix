{ mkDerivation, base, bytestring, crypton-socks, lib, network
, network-bsd, safe-exceptions, transformers
}:
mkDerivation {
  pname = "network-simple";
  version = "0.4.5";
  src = ./.;
  libraryHaskellDepends = [
    base bytestring crypton-socks network network-bsd safe-exceptions
    transformers
  ];
  homepage = "https://hackage.haskell.org/package/network-simple";
  description = "Simple network sockets usage patterns";
  license = lib.licenses.bsd3;
}
