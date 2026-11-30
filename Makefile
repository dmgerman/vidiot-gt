# Makefile for vidiot-gt.
#
# Package-specific settings only; every shared rule lives in
# Makefile.common, which is an identical copy across the dmg packages.
# Run `make help' for the target list, and see the header of
# Makefile.common for what each variable below controls.

PACKAGE = vidiot-gt

# In byte-compile order: each file requires only those before it.
EL_FILES = vidiot-gt-vtt.el vidiot-gt-youtube.el vidiot-gt-util.el \
           vidiot-gt-list.el vidiot-gt-summary.el vidiot-gt-subscriptions.el \
           vidiot-gt.el

# No runtime dependencies — vidiot-gt uses only built-in libraries
# (url, json, iso8601, auth-source, cl-lib).  `package-lint' is the
# lint tool itself.
DEPS = package-lint

# Offline suite only, one file per source file plus the shared helpers.
# test/vidiot-gt-live-test.el is deliberately excluded from `test' and
# reachable through `make test-live'.
TEST_FILES = test/vidiot-gt-test-helpers.el \
             test/vidiot-gt-vtt-test.el test/vidiot-gt-youtube-test.el \
             test/vidiot-gt-util-test.el test/vidiot-gt-list-test.el \
             test/vidiot-gt-summary-test.el test/vidiot-gt-subscriptions-test.el

INFO_SRC = readme.org

HELP_EXTRA = "  make test-live      run the live YouTube API suite (opt-in)" \
             "  make test-all       test + test-live"

include Makefile.common

# Live integration tests against the real YouTube API.  Reads the key
# from authinfo via `vidiot-gt--get-api-key'.  Individual tests skip
# themselves when the key is unavailable, so `make test-live' with no
# key is a no-op rather than a failure.  NOT wired into `check' or CI
# (MELPA-facing runs never carry a key, and quota is finite).
.PHONY: test-live test-all

test-live:
	$(EMACS) -Q --batch --eval "(setq load-prefer-newer t)" -L . \
	  -l test/vidiot-gt-live-test.el \
	  -f ert-run-tests-batch-and-exit

test-all: test test-live
