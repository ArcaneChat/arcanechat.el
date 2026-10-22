EMACS ?= emacs
RPC_SERVER ?= deltachat-rpc-server
RELAY ?= ci-chatmail.testrun.org
BATCH = $(EMACS) -Q --batch -L . -L test

.PHONY: all compile test e2e clean

all: compile test

compile:
	$(BATCH) --eval '(setq byte-compile-error-on-warn t)' -f batch-byte-compile deltachat.el

test:
	$(BATCH) -l test/deltachat-test.el -f ert-run-tests-batch-and-exit

e2e:
	DELTACHAT_RPC_SERVER=$(RPC_SERVER) DELTACHAT_TEST_RELAY=$(RELAY) \
	  $(BATCH) -l test/deltachat-e2e.el -f ert-run-tests-batch-and-exit

clean:
	rm -f *.elc test/*.elc
