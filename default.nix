{ lib
, buildDunePackage
, monads
, parsexp
, pprint
, ppx_here
, sail
, yojson
}:

# The plugin and the libraries it embeds (common, sail_rewrites, nanosail, microsail), one dune package
buildDunePackage {
  pname = "sail_katamaran_backend";
  version = "0.1";

  src = ./.;

  buildInputs = [
    monads
    parsexp
    pprint
    ppx_here
    yojson
  ];

  propagatedBuildInputs = [
    sail
  ];

  meta = with lib; {
    homepage = "https://github.com/katamaran-project/sail-backend";
    description = "Sail backend for the Katamaran project";
    maintainers = with maintainers; [ skeuchel ];
    license = licenses.bsd2;
  };
}
