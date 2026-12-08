{ lib, frameworkSource }:
let
  root = /. + builtins.unsafeDiscardStringContext (toString frameworkSource);
in lib.fileset.toSource {
  inherit root;
  fileset = lib.fileset.unions [
    (root + "/core")
    (root + "/integrations")
    (lib.fileset.maybeMissing (root + "/foundation/basics"))
  ];
}
