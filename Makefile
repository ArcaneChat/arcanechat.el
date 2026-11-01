EMACS ?= emacs
RPC_SERVER ?= deltachat-rpc-server
RELAY ?= ci-chatmail.testrun.org
# a second relay for the relay tests; empty skips them
RELAY2 ?=
# a Python with PySide6 for running an app; empty skips that test
WEBXDC_PYTHON ?=
BATCH = $(EMACS) -Q --batch -L . -L test
VERSION = $(shell sed -n 's/^;; Version: //p' deltachat.el)
# what the package holds besides deltachat.el
DATA = deltachat-webxdc.py deltachat-call.html maps.xdc

.PHONY: all compile test e2e notify package package-test clean

all: compile test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile deltachat.el

test:
	$(BATCH) -l test/deltachat-test.el -f ert-run-tests-batch-and-exit

e2e:
	DELTACHAT_RPC_SERVER=$(RPC_SERVER) DELTACHAT_TEST_RELAY=$(RELAY) DELTACHAT_TEST_RELAY2=$(RELAY2) \
	DELTACHAT_TEST_WEBXDC_PYTHON=$(WEBXDC_PYTHON) \
	  $(BATCH) -l test/deltachat-e2e.el -f ert-run-tests-batch-and-exit

# a graphical Emacs (EMACS_GUI) on a DISPLAY, in a D-Bus session of its own
EMACS_GUI ?= $(EMACS)
notify:
	@log=$$(mktemp); result=$$(mktemp); \
	DELTACHAT_RPC_SERVER=$(RPC_SERVER) DELTACHAT_TEST_RELAY=$(RELAY) NO_AT_BRIDGE=1 \
	DELTACHAT_NOTIFY_LOG=$$log DELTACHAT_NOTIFY_RESULT=$$result \
	  dbus-run-session -- sh -c '$(EMACS) -Q --batch -l test/notify-service.el & service=$$!; sleep 2; \
	    $(EMACS_GUI) -Q -L . -L test -l test/deltachat-notify-test.el; kill $$service'; \
	cat $$log $$result; \
	grep -q "^NOTIFY .*title=\"Bob\" body=\"are you there? &lt;3 &amp; more\"" $$log && \
	grep -q "^CLOSE" $$log && grep -q "opened by the click: t" $$result && \
	grep -q "open notifications left: 0" $$result && echo "notify: ok"

# deltachat-VERSION.tar, for M-x package-install-file
package:
	rm -rf deltachat-$(VERSION) && mkdir deltachat-$(VERSION)
	cp deltachat.el $(DATA) README.md deltachat-$(VERSION)/
	echo '(define-package "deltachat" "$(VERSION)" "Delta Chat client on top of deltachat-rpc-server" (quote ((emacs "28.1"))))' \
	  > deltachat-$(VERSION)/deltachat-pkg.el
	tar cf deltachat-$(VERSION).tar deltachat-$(VERSION) && rm -rf deltachat-$(VERSION)

# installs that .tar into an empty package directory, where its files must come along
package-test: package
	dir=$$(mktemp -d); \
	$(EMACS) -Q --batch --eval "(progn (require 'package) (setq package-user-dir \"$$dir\") \
	  (package-initialize) (package-install-file \"deltachat-$(VERSION).tar\") (require 'deltachat) \
	  (dolist (f '(\"$(subst $() ,\" \",$(DATA))\")) (deltachat--file f)) (message \"package: ok\"))"; \
	status=$$?; rm -rf $$dir; exit $$status

clean:
	rm -rf *.elc test/*.elc deltachat-*.tar
