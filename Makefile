.PHONY: clean clean-all solutions

build:
ifeq ($(num),)
	@echo Please provide argument num
	@echo make build num=xx
else
	./build.sh $(num) $(deadline)
endif

clean:
	find -name "*.aux" -delete 
	find -name "*.log" -delete
	find -name "*.out" -delete

clean-all: clean
	find -name "*.pdf" -delete

solutions:
	find solutions -name "*.tex" | xargs  pdflatex --output-directory=solutions "{}"
