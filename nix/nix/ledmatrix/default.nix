{ bddap, stdenv, python3, ... }:
let
  python = python3.withPackages (ps: [ ps.psutil ]);
  checkPython = python3.withPackages (ps: [ ps.mypy ]);
  firmware = bddap.ledmatrix-firmware;
  firmwareSrc = bddap.sources.ledmatrix-firmware;
  firmwareVersion = (builtins.fromTOML (builtins.readFile "${firmwareSrc}/Cargo.toml")).workspace.package.version;
in stdenv.mkDerivation {
  pname = "ledmatrix";
  version = firmware.version;
  src = ./.;

  postPatch = ''
    substituteInPlace ledmatrixd.py ledmatrix_flash.py \
      --replace-fail "#!/usr/bin/env python3" "#!${python}/bin/python3 -sE"
    substituteInPlace ledmatrix_flash.py --replace-fail @uf2@ ${firmware}/ledmatrix.uf2
    substituteInPlace ledmatrix.py --replace-fail @firmware_version@ ${firmwareVersion}
    cp ${firmwareSrc}/examples/animate.py .
  '';

  dontBuild = true;
  doCheck = true;
  checkPhase = ''
    runHook preCheck
    MYPY_CACHE_DIR=$TMPDIR/mypy ${checkPython}/bin/python -m mypy --strict --follow-imports=skip ledmatrix.py ledmatrixd.py ledmatrix_flash.py test_ledmatrix.py
    LEDMATRIX_FIRMWARE=${firmwareSrc} ${python}/bin/python -m unittest -v test_ledmatrix
    runHook postCheck
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    XDG_CONFIG_HOME=$TMPDIR timeout 2 $out/bin/ledmatrixd 2> ledmatrixd.log || true
    grep -F "loaded $out/lib/ledmatrix/default_frame.py" ledmatrixd.log
    mkdir -p $TMPDIR/ledmatrix
    printf 'import psutil\ndef frame(t):\n    return [[psutil.cpu_count() and 0.5] * 9] * 34\n' > $TMPDIR/ledmatrix/frame.py
    XDG_CONFIG_HOME=$TMPDIR timeout 2 $out/bin/ledmatrixd 2> ledmatrixd.log || true
    grep -F "loaded $TMPDIR/ledmatrix/frame.py" ledmatrixd.log
    $out/bin/ledmatrix-flash --help > /dev/null
  '';

  installPhase = ''
    runHook preInstall
    install -Dm644 -t $out/lib/ledmatrix ledmatrix.py animate.py default_frame.py
    install -Dm755 -t $out/lib/ledmatrix ledmatrixd.py ledmatrix_flash.py
    mkdir -p $out/bin
    ln -s $out/lib/ledmatrix/ledmatrixd.py $out/bin/ledmatrixd
    ln -s $out/lib/ledmatrix/ledmatrix_flash.py $out/bin/ledmatrix-flash
    runHook postInstall
  '';
}
