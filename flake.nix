{
  description = "Ultralisp development shell";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/3146c6aa9995e7351a398e17470e15305e6e18ff";

  outputs = { nixpkgs, ... }: {
    devShells = nixpkgs.lib.genAttrs [
      "aarch64-darwin"
      "x86_64-darwin"
      "aarch64-linux"
      "x86_64-linux"
    ] (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        replInit = pkgs.writeText "ultralisp-repl-init.lisp" ''
          (ql:quickload :cffi)
          (pushnew #P"${pkgs.libev}/lib/" cffi:*foreign-library-directories* :test #'equal)
        '';
        startEmacs = pkgs.writeShellScriptBin "ultralisp-emacs" ''
          exec qlot exec ros emacs -nw "$@" --eval \
            '(progn
               (setq inferior-lisp-program "ros -Q -l ${replInit} run")
               (with-eval-after-load (quote sly)
                 (add-to-list (quote sly-lisp-implementations)
                              (list (quote ultralisp) (split-string inferior-lisp-program)))
                 (setq sly-default-lisp (quote ultralisp))))'
        '';
      in {
        default = pkgs.mkShellNoCC {
          packages = [ startEmacs ];
        };
      });
  };
}
