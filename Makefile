all: tangle

tangle: martin.org
	emacs -Q --batch -l ob-tangle --eval '(org-babel-tangle-file "martin.org")'

clean:
	rm -rf build/
