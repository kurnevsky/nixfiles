{
  lib,
  rustPlatform,
  fetchFromGitHub,
}:

rustPlatform.buildRustPackage {
  pname = "kropki-server";
  version = "0.0.1";

  src = fetchFromGitHub {
    owner = "pointsgame";
    repo = "oppai-rs";
    rev = "afde441a3fde761b8c14c38d4b0e9093a92ad55a";
    hash = "sha256-h5PklMsWqL4wWDvMh3OyrnDX96c8FbFBgls+RtQUuKA=";
  };

  buildAndTestSubdir = "server";

  cargoHash = "sha256-fGz53Dkj4Py9V+X0g/eWHu0aOjtXoqU11tdC2phD1GQ=";

  meta = with lib; {
    description = "Kropki server";
    homepage = "https://github.com/pointsgame/oppai-rs";
    license = [ licenses.agpl3Plus ];
    platforms = platforms.linux;
    maintainers = with maintainers; [ kurnevsky ];
    mainProgram = "kropki";
  };
}
