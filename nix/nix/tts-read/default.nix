{ stdenv, lib, fetchurl, fetchFromGitHub, python3, gtk4, gobject-introspection, wrapGAppsHook4, gst_all_1, pipewire, ... }:
let
  engine = engines.kokoro;

  engines = {
    kokoro = {
      module = ./engines/kokoro.py;
      deps = ps: [ ps.kokoro ps.spacy-models.en_core_web_sm ];
      weights = {
        "@config@" = huggingface "hexgrad/Kokoro-82M" "main" "config.json" "sha256-WrsB4kA7ByvwPQT94WBEPiCdeg2tSaQjvhUZa5tDwX8=";
        "@model@" = huggingface "hexgrad/Kokoro-82M" "main" "kokoro-v1_0.pth" "sha256-SW26EY0aWPXz2y78iNvcIW4Eg/yJ/m5H7h8sU/GK0eQ=";
        "@voice@" = huggingface "hexgrad/Kokoro-82M" "main" "voices/af_heart.pt" "sha256-CrVwm4/6sZv9hJzRHZj3W2CvdzMlOtDWexI4KhAstP8=";
      };
    };
    velvetvoice = {
      module = ./engines/velvetvoice.py;
      deps = ps: [ (velvet-tts ps) ];
      weights = {
        "@bundle@" = huggingface "YatharthS/VelvetVoice" "6f00ac82c9e6035f69c069e7031ad3013116f39a" "tts_backbone/velvet_small.pt" "sha256-PHjakeCQUlW2NtN+utSJVcVDyNFj/Wc+lAQpTjRMIJw=";
      };
    };
  };

  huggingface = repo: rev: name: hash:
    fetchurl {
      url = "https://huggingface.co/${repo}/resolve/${rev}/${name}";
      inherit hash;
    };

  # velvet_tts imports llama-cpp and huggingface-hub at package import; the removed packages serve only its voice designer, text normalizer and 48 kHz enhancer, which tts-read never calls.
  velvet-tts = ps:
    ps.buildPythonPackage {
      pname = "velvet-tts";
      version = "0.4.0";
      pyproject = true;
      src = fetchFromGitHub {
        owner = "ysharma3501";
        repo = "VelvetVoice";
        rev = "905dd332fc006fda2038a0de3d95ffe12a994f2d";
        hash = "sha256-wb94JnW3I/+Mxf8LkRPuulcxd4C33V08s5eVd1n/0M8=";
      };
      build-system = [ ps.setuptools ];
      dependencies = [ (pocket-tts ps) ps.llama-cpp-python ps.huggingface-hub ps.scipy ];
      pythonRemoveDeps = [ "wetext" "pedalboard" "miocodec" "vocos" "sentence-transformers" ];
    };

  pocket-tts = ps:
    ps.pocket-tts.overridePythonAttrs (old: {
      version = "4.0.1";
      src = fetchFromGitHub {
        owner = "kyutai-labs";
        repo = "pocket-tts";
        tag = "v4.0.1";
        hash = "sha256-wSYp4wcqMYkqpWjN/X7gePlPWf63VSAsAAF4LOckDTw=";
      };
      dependencies = old.dependencies ++ [ ps.tokenizers ];
    });

  deps = ps: engine.deps ps ++ [ ps.pygobject3 ps.numpy ];
  python = python3.withPackages deps;
  checkPython = python3.withPackages (ps: deps ps ++ [ ps.mypy ps.pygobject-stubs ]);
in stdenv.mkDerivation {
  pname = "tts-read";
  version = "0.1.0";
  src = ./.;

  nativeBuildInputs = [ wrapGAppsHook4 gobject-introspection ];
  buildInputs = [
    gtk4
    python
    gst_all_1.gstreamer
    gst_all_1.gst-plugins-base
    gst_all_1.gst-plugins-good
    pipewire
  ];

  postPatch = ''
    cp ${engine.module} engine.py
    substituteInPlace tts_read.py --replace-fail "#!/usr/bin/env python3" "#!${python}/bin/python3"
  '' + lib.concatStrings (lib.mapAttrsToList (placeholder: file: ''
    substituteInPlace engine.py --replace-fail ${placeholder} ${file}
  '') engine.weights);

  preFixup = ''
    gappsWrapperArgs+=(--set HF_HUB_OFFLINE 1 --prefix PYTHONPATH : $out/lib/tts-read)
  '';

  doCheck = true;
  checkPhase = ''
    runHook preCheck
    MYPY_CACHE_DIR=$TMPDIR/mypy ${checkPython}/bin/python -m mypy --strict --follow-untyped-imports tts_read.py engine.py test_tts_read.py
    HOME=$TMPDIR HF_HUB_OFFLINE=1 ${python}/bin/python -m unittest -v test_tts_read
    runHook postCheck
  '';

  installPhase = ''
    runHook preInstall
    install -Dm755 tts_read.py $out/bin/tts-read
    install -Dm644 engine.py $out/lib/tts-read/engine.py
    runHook postInstall
  '';
}
