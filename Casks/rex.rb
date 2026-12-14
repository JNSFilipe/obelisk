# Rex has no homebrew/cask entry, so this repository is also a tap
# (jnsfilipe/obelisk, declared in nix/homebrew.nix) that ships its cask.
# Rex updates itself through Sparkle; bump version/sha256 only to change what
# a fresh install gets.
cask "rex" do
  version "1.0.1,2338"
  sha256 "619c079c70ec5e20bdde86fa58c1b5549ac4abfeefb5bda58b89931c3e6d5aed"

  url "https://blob.superlogical.com/public/rex-app/preview-arm64/Rex-#{version.csv.first}-#{version.csv.second}.dmg"
  name "Rex"
  desc "Terminal multiplexer app"
  homepage "https://superlogical.com/"

  livecheck do
    url "https://blob.superlogical.com/public/rex-app/preview-arm64/appcast.xml"
    strategy :sparkle
  end

  auto_updates true
  depends_on arch: :arm64
  depends_on macos: :sequoia

  app "Rex.app"
end
