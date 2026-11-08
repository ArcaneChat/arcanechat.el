EMACS ?= emacs
RPC_SERVER ?= deltachat-rpc-server
RELAY ?= ci-chatmail.testrun.org
# a second relay for the relay tests; empty skips them
RELAY2 ?=
# a Python with PySide6 for the tests of the windows; empty skips them
ARCANECHAT_PYTHON ?=
BATCH = $(EMACS) -Q --batch -L . -L test
VERSION = $(shell sed -n 's/^;; Version: //p' arcanechat.el)
LISP = arcanechat-rpc.el arcanechat-chat.el arcanechat-chatlist.el arcanechat-contacts.el arcanechat-qt.el arcanechat-apps.el arcanechat-media.el arcanechat.el
# what the package holds besides its Lisp
DATA = arcanechat-webview.py arcanechat-qt.py arcanechat-call.html maps.xdc

.PHONY: all compile test e2e notify package package-test clean

all: compile test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile $(LISP)

test:
	$(BATCH) -l test/arcanechat-test.el -f ert-run-tests-batch-and-exit

e2e:
	ARCANECHAT_RPC_SERVER=$(RPC_SERVER) ARCANECHAT_TEST_RELAY=$(RELAY) ARCANECHAT_TEST_RELAY2=$(RELAY2) \
	ARCANECHAT_TEST_PYTHON=$(ARCANECHAT_PYTHON) \
	  $(BATCH) -l test/arcanechat-e2e.el -f ert-run-tests-batch-and-exit

# a graphical Emacs (EMACS_GUI) on a DISPLAY, in a D-Bus session of its own
EMACS_GUI ?= $(EMACS)
notify:
	@log=$$(mktemp); result=$$(mktemp); \
	ARCANECHAT_RPC_SERVER=$(RPC_SERVER) ARCANECHAT_TEST_RELAY=$(RELAY) NO_AT_BRIDGE=1 \
	ARCANECHAT_NOTIFY_LOG=$$log ARCANECHAT_NOTIFY_RESULT=$$result \
	  dbus-run-session -- sh -c '$(EMACS) -Q --batch -l test/notify-service.el & service=$$!; sleep 2; \
	    $(EMACS_GUI) -Q -L . -L test -l test/arcanechat-notify-test.el; kill $$service'; \
	cat $$log $$result; \
	grep -q "^NOTIFY .*title=\"Bob\" body=\"are you there? &lt;3 &amp; more\"" $$log && \
	grep -q "^CLOSE" $$log && grep -q "opened by the click: t" $$result && \
	grep -q "open notifications left: 0" $$result && echo "notify: ok"

# arcanechat-VERSION.tar, for M-x package-install-file
package:
	rm -rf arcanechat-$(VERSION) && mkdir arcanechat-$(VERSION)
	cp $(LISP) $(DATA) README.md arcanechat-$(VERSION)/
	echo '(define-package "arcanechat" "$(VERSION)" "ArcaneChat client on top of deltachat-rpc-server" (quote ((emacs "28.1"))))' \
	  > arcanechat-$(VERSION)/arcanechat-pkg.el
	tar cf arcanechat-$(VERSION).tar arcanechat-$(VERSION) && rm -rf arcanechat-$(VERSION)

# installs that .tar into an empty package directory, where its files must come along
package-test: package
	dir=$$(mktemp -d); \
	$(EMACS) -Q --batch --eval "(progn (require 'package) (setq package-user-dir \"$$dir\") \
	  (package-initialize) (package-install-file \"arcanechat-$(VERSION).tar\") (require 'arcanechat) \
	  (dolist (f '(\"$(subst $() ,\" \",$(DATA))\")) (arcanechat--file f)) (message \"package: ok\"))"; \
	status=$$?; rm -rf $$dir; exit $$status

clean:
	rm -rf *.elc test/*.elc arcanechat-*.tar
