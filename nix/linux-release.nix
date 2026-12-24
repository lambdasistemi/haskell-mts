# The Linux release files of mts: the AppImage, DEB and RPM of the shared
# packaging of paolino/dev-assets, and for a release each of them again under
# the name releases have used. The DEB and the RPM install under /opt/mts,
# writable by root alone.
{ pkgs, system, mkLinuxArtifacts, bundlers, version, devVersion, mts, }:
let
  shared = artifactVersion:
    mkLinuxArtifacts {
      inherit pkgs system bundlers version artifactVersion;
      executableName = "mts";
      glibcPackage = mts;
    };
  mkArtifacts = artifactVersion: oldName:
    let base = "mts-${artifactVersion}-x86_64-linux";
    in pkgs.runCommand "${base}-linux-artifacts" { } ''
      mkdir -p "$out"
      for kind in AppImage deb rpm; do
        cp ${shared artifactVersion}/${base}.$kind "$out/"
        ${
          pkgs.lib.optionalString (oldName != null)
          ''cp "$out/${base}.$kind" "$out/${oldName}.$kind"''
        }
      done
    '';
in {
  release = mkArtifacts version "mts-v${version}";
  dev = mkArtifacts devVersion null;
}
