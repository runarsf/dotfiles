_: {
  perSystem =
    { pkgs, ... }:
    {
      packages.htmx-html-ls = pkgs.writeShellApplication {
        name = "vscode-html-language-server";
        runtimeInputs = [ pkgs.nodejs ];
        text = ''
          exec node ${./htmx-lsp-proxy.mjs} \
            --data ${./htmx4.html-data.json} \
            -- ${pkgs.vscode-langservers-extracted}/bin/vscode-html-language-server "$@"
        '';
      };
    };
}
