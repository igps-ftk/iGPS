include ../../../../compiler.config

all: psgrn





X11LIB = 
II = 

psgrn : psgmain.f   
	$(FTN) *.f  -o psgrn $(FFLAGS)
#	rm -f psgrn.o

install:
	$(INSTALL) psgrn $(bindir)

uninstall:
	rm -f $(bindir)/psgrn

clean:
	rm -f *.a *.o *core

cleanall:
	rm -f *.a *.o *core psgrn
# End of Makefile
