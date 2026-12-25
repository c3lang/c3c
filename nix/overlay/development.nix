final: prev: {
  c3c-dev-shell = final.callPackage ../shell.nix {
    c3c = prev.c3c.override {
      debug = true;
    };
  };
}
