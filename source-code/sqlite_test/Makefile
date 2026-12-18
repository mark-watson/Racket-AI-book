RACKET ?= racket
RACO   ?= raco

.PHONY: run run-disk test compile clean

run:
	$(RACKET) memory_store.rkt

run-disk:
	$(RACKET) disk_example.rkt

test:
	$(RACO) test tests.rkt

compile:
	$(RACO) make memory_store.rkt disk_example.rkt tests.rkt

clean:
	rm -rf compiled *.db *.db-wal *.db-shm *.rkt~ *.rkt#*
