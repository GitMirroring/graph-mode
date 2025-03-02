NAME=graph-mode
VERSION=$(shell sed -n -e '/^;; Version/s/^;; Version: \([0-9\.]*\).*/\1/p' graph-mode.el)
pkg=$(NAME)-$(VERSION)

EL_FILES=graph-mode.el transform.el graph-element-form.el graph-settings.el \
	bezier.el xcss.el

FILES=$(EL_FILES) COPYING graph-mode.info dir

all: $(pkg).tar graph-mode.dvi

graph-mode.dvi: version.texinfo

$(pkg).tar: $(foreach f,$(FILES) $(NAME)-pkg.el,$(pkg)/$f)
	tar -cf $@ $^
	emacs -batch --eval='(package-install-file "$@")' || ($(RM) $@ && false)

$(NAME)-pkg.el: $(NAME)-pkg.el.in
	sed -e 's/%%NAME%%/"$(NAME)"/g' \
	-e 's/%%VERSION%%/"$(VERSION)"/g' \
	$< > $@

version.texinfo:
	printf '@set version $(VERSION)\n' > $@

graph-mode.info: graph-mode.texi version.texinfo
	$(MAKEINFO) -v $<  -o $@

dir: graph-mode.info
	install-info $< $@

$(pkg)/%: %
	cp $< $(dir $@)

$(pkg)/%.el: %.el
	mkdir -p $(dir $@)
	emacs -batch --eval='(push "$(PWD)" load-path)' -f batch-byte-compile $<
	cp $< $(dir $@)



.PHONY: clean
clean:
	$(RM) -r $(pkg)
	$(RM) $(pkg).tar
	$(RM) $(NAME)-pkg.el
	$(RM) dir *.elc
	$(RM) graph-mode.info
	$(RM) graph-mode.aux
	$(RM) graph-mode.dvi
	$(RM) graph-mode.log
	$(RM) graph-mode.toc
	$(RM) graph-mode.vr
	$(RM) graph-mode.vrs

.PHONY: really-clean
really-clean: clean
	$(RM) -r ~/.emacs.d/elpa/$(pkg)



TEST_FILES=bezier-test.el graph-test.el transform-test.el xcss-test.el

.PHONY: check check0 check1 check2 check3 check4
check: check0 check1 check2 check3 check4

check0: $(EL_FILES) $(TEST_FILES)
	emacs -batch --eval='(let() (push "$(PWD)" load-path) $(foreach f,$^,(load-file "$f")) (ert-run-tests-batch t))'

check1: $(EL_FILES) $(TEST_FILES)
	! grep -n '^ *)[ )]*$$' $^
	! grep -n '^ *([ (]*$$' $^

check2: $(EL_FILES) $(TEST_FILES)
	codespell $^

check3: $(EL_FILES) $(TEST_FILES)
	! grep '	' $^
	! grep ' $$' $^

## Check we have remembered to increment the version number
check4: graph-mode.el
	export dir=/tmp ; \
	emacs -batch --eval='(let() (push "$(PWD)" load-path) (load-file "graph-mode.el") (princ (format "%s" the-version)))' > $$dir/xx && \
	printf $(VERSION) > $$dir/yy ; \
	diff $$dir/xx $$dir/yy
