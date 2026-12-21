{
  lib,
  stdenv,
  cmake,
  ninja,
  pkg-config,
  makeWrapper,
  fetchFromGitea,
  ffmpeg-headless,
  openblas,
  python3,
  curl,
  jq,
  coreutils,
  gawk,
  findutils,
  gnused,
  gnugrep,

  rocmPackages,
  gpuTargets ? builtins.concatStringsSep ";" rocmPackages.clr.gpuTargets,
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "radiance";
  version = "2.11.0";

  src = fetchFromGitea {
    domain = "codeberg.org";
    owner = "StillDeadcode";
    repo = "radiance";
    tag = "v${finalAttrs.version}";
    hash = "sha256-t4rxZSSPslRESKN2pv9AbktVE1OG8JdGkL+D+lG9z2k=";
  };

  nativeBuildInputs = [
    cmake
    ninja
    pkg-config
    makeWrapper
  ];

  buildInputs = [
    ffmpeg-headless
    openblas
    python3
  ]
  ++ (with rocmPackages; [
    clr
    rocm-runtime
  ]);

  cmakeFlags = [
    (lib.cmakeFeature "CMAKE_BUILD_TYPE" "Release")
    (lib.cmakeBool "RAD_BUILD_TESTS" false)
    (lib.cmakeFeature "RAD_WITH_HIP" "ON")
    (lib.cmakeFeature "RAD_WITH_FFMPEG" "ON")
    (lib.cmakeFeature "RAD_HIPCC" "${rocmPackages.clr}/bin/hipcc")
    (lib.cmakeFeature "RAD_GPU_TARGETS" gpuTargets)
    (lib.cmakeFeature "CMAKE_HIP_COMPILER" "${rocmPackages.clr.hipClangPath}/clang++")
    (lib.cmakeFeature "CMAKE_HIP_ARCHITECTURES" gpuTargets)
  ];

  # arch/inkling2/inkling2.cpp passes a non-literal format string.
  hardeningDisable = [ "format" ];

  env = {
    ROCM_PATH = "${rocmPackages.clr}";
    HIP_DEVICE_LIB_PATH = "${rocmPackages.rocm-device-libs}/amdgcn/bitcode";
  };

  # The engine runs hfget.sh to download models given as a Hugging Face repo id.
  postFixup = ''
    wrapProgram $out/libexec/radiance/hfget.sh \
      --prefix PATH : ${
        lib.makeBinPath [
          curl
          jq
          coreutils
          gawk
          findutils
          gnused
          gnugrep
        ]
      }
  '';

  meta = {
    description = "Inference server for AMD GPUs written in C++20 and HIP";
    homepage = "https://codeberg.org/StillDeadcode/radiance";
    license = lib.licenses.asl20;
    mainProgram = "radiance";
    platforms = [ "x86_64-linux" ];
  };
})
