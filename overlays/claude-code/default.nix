final: prev: {
  claude-code = prev.claude-code.overrideAttrs (
    finalAttrs: prevAttrs:
    let
      platform = "${prev.stdenv.hostPlatform.node.platform}-${prev.stdenv.hostPlatform.node.arch}";
    in
    {
      version = "2.1.340";
      src = prev.fetchurl {
        url = "https://downloads.claude.ai/claude-code-releases/${finalAttrs.version}/${platform}/claude.zst";
        sha256 = "sha256-/uKYEolPWi+Ez03DuIhVWNWV2BDrC5zCP6sWSU/PEIM=";
      };
    }
  );
}
