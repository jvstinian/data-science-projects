.PHONY: clean

cg: cg-ch02.c
	gcc -g -Og -Wall -Wextra cg-ch02.c `pkg-config --libs sdl2` -lm -o cg-ch02

clean:
	@rm -f *.ali
	@rm -f cg-ch02.o cg
