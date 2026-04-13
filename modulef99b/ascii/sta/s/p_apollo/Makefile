# Nombre_de_fichiers_.fc : 27
# Valeur_de_MAXSUB  : 330
.SUFFIXES: .a .f .c .o
.c.a:
	@cd $(CompileDir) ; if $(CC) $(CIFLAGS) $(CCFLAGS)   $(sourceDir)/$< >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;        fi
.f.a:
	@cd $(CompileDir) ; if $(F77) $(F77FLAGS) $(sourceDir)/$<  >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;       fi
(%.o):%.c
	@cd $(CompileDir) ; if $(CC) $(CIFLAGS) $(CCFLAGS)   $(sourceDir)/$< >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;        fi
(%.o):%.f
	@cd $(CompileDir) ; if $(F77) $(F77FLAGS) $(sourceDir)/$<  >>$(output) 2>>$(output) ;\
        then : ;\
        else echo  erreur compile de $(sourceDir)/$< >>$(ListErr) ;\
             echo  -- erreur compile de : $(sourceDir)/$< ;       fi
$(LIB): $(CompileDir) \
$(LIB)(attach_vf.o) \
$(LIB)(copie_screen.o) \
$(LIB)(curs_dir.o) \
$(LIB)(detach_vf.o) \
$(LIB)(fonts.o) \
$(LIB)(hard80.o) \
$(LIB)(hrdcp5.o) \
$(LIB)(inq_screen.o) \
$(LIB)(itrct5.o) \
$(LIB)(output_vf.o) \
$(LIB)(perif5.o) \
$(LIB)(perif8.o) \
$(LIB)(perifb.o) \
$(LIB)(perifc.o) \
$(LIB)(plot_file.o) \
$(LIB)(print_err.o) \
$(LIB)(print_error.o) \
$(LIB)(resimg.o) \
$(LIB)(savimg.o) \
$(LIB)(send_image.o) \
$(LIB)(set_bmp.o) \
$(LIB)(set_curseur.o) \
$(LIB)(set_pat_fill.o) \
$(LIB)(strvec_vf.o) \
$(LIB)(symbole_c.o) \
$(LIB)(thick_l.o) \
$(LIB)(uncar_apollo.o)
	cd $(CompileDir);$(AR) $(ARFLAGS) $@ *.o
	rm -r -f  $(CompileDir)
	if [ -n "$(RANLIB)" ] ;  then cd /tmp ; $(RANLIB) $@; fi; exit 0
	@echo $@ is up to date

$(CompileDir): FORCE
	@if [ -d $@ ] ; then  cd $@;$(AR) $(ARFLAGS) $(LIB) *.o;rm -f  *;\
        else mkdir $@;fi; \
        cd $@ ; ln -s $(MR)/ascii/$(MV)/s/include/[a-f]* . ;\
        ln -s $(MR)/ascii/$(MV)/s/include/[g-m]* . ;\
        ln -s $(MR)/ascii/$(MV)/s/include/[n-s]* . ;\
        ln -s $(MR)/ascii/$(MV)/s/include/[t-z]* . ;\
        exit 0

FORCE:

.o.a:;

curs_dir.f:../include/key_board.ins 
	touch $@
fonts.f:../include/sysdmfonts.ins 
	touch $@
itrct5.f:../include/key_board.ins 
	touch $@
perif8.f:../include/spectrum_rvb.ins 
	touch $@
perifb.f:../include/spectrum_rvb.ins 
	touch $@
