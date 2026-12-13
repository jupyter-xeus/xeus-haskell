Module.preRun = Module.preRun || [];

Module.preRun.push(function() {
  ENV.MHSDIR = "/share/microhs";
  ENV.MHS_LIBRARY_PATH = "/usr/lib/haskell-packages/microhs";
  ENV.MHS_PACKAGE_PATH = Module.ENV.MHS_PACKAGE_PATH || "/usr/lib/microhs/packages-db";
  Module.ENV.MHS_PACKAGE_PATH = ENV.MHS_PACKAGE_PATH;
  Module.ENV.MHSDIR = ENV.MHSDIR;
  Module.ENV.MHS_LIBRARY_PATH = ENV.MHS_LIBRARY_PATH;
});

