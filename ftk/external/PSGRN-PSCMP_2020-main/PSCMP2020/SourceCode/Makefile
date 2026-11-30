include ../../../../compiler.config

all: pscmp





X11LIB = 
II = 

pscmp : pscmain.f   
	$(FTN) *.f  -o pscmp $(FFLAGS)
#	rm -f pscmp.o

install:
	$(INSTALL) pscmp $(bindir)

uninstall:
	rm -f $(bindir)/pscmp

clean:
	rm -f *.a *.o *core

cleanall:
	rm -f *.a *.o *core pscmp
# End of Makefile
