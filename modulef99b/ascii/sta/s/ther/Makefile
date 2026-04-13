# Nombre_de_fichiers_.fc : 230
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
$(LIB)(calq21.o) \
$(LIB)(calt21.o) \
$(LIB)(caltem.o) \
$(LIB)(co1hex.o) \
$(LIB)(coehex.o) \
$(LIB)(coequa.o) \
$(LIB)(coetet.o) \
$(LIB)(coetri.o) \
$(LIB)(crm3h1.o) \
$(LIB)(crm3t1.o) \
$(LIB)(crmq10.o) \
$(LIB)(crmq21.o) \
$(LIB)(crmt10.o) \
$(LIB)(crmt21.o) \
$(LIB)(csmq21.o) \
$(LIB)(csmt21.o) \
$(LIB)(dif3h1.o) \
$(LIB)(dobthe.o) \
$(LIB)(elnofa.o) \
$(LIB)(faccho.o) \
$(LIB)(fluxt1.o) \
$(LIB)(fluxt2.o) \
$(LIB)(fluxth.o) \
$(LIB)(fpoint.o) \
$(LIB)(matjac.o) \
$(LIB)(remtem.o) \
$(LIB)(syminv.o) \
$(LIB)(t12sur.o) \
$(LIB)(t13l2c.o) \
$(LIB)(t13sur.o) \
$(LIB)(t1ap1d.o) \
$(LIB)(t1ap2c.o) \
$(LIB)(t1ap3d.o) \
$(LIB)(t1aq1c.o) \
$(LIB)(t1aq2c.o) \
$(LIB)(t23del.o) \
$(LIB)(t23l2c.o) \
$(LIB)(t33inv.o) \
$(LIB)(t33l2c.o) \
$(LIB)(t43l2c.o) \
$(LIB)(t73con.o) \
$(LIB)(tc2p1d.o) \
$(LIB)(tc2p2c.o) \
$(LIB)(tc2p2d.o) \
$(LIB)(tc2q1d.o) \
$(LIB)(tc2q2c.o) \
$(LIB)(tc2q2d.o) \
$(LIB)(tc3p1d.o) \
$(LIB)(tc3q1d.o) \
$(LIB)(tc3q2c.o) \
$(LIB)(tc3q2d.o) \
$(LIB)(tc3q2x.o) \
$(LIB)(tc3r1d.o) \
$(LIB)(tcm3h1.o) \
$(LIB)(tcm3t1.o) \
$(LIB)(tcmq10.o) \
$(LIB)(tcmq21.o) \
$(LIB)(tcmt10.o) \
$(LIB)(tcmt21.o) \
$(LIB)(tcteq2.o) \
$(LIB)(tcthd2.o) \
$(LIB)(td2dcd.o) \
$(LIB)(td2i1d.o) \
$(LIB)(td2p1d.o) \
$(LIB)(td2p1s.o) \
$(LIB)(td2p1v.o) \
$(LIB)(td2p2c.o) \
$(LIB)(td2p2d.o) \
$(LIB)(td2p2s.o) \
$(LIB)(td2p3d.o) \
$(LIB)(td2q1d.o) \
$(LIB)(td2q2c.o) \
$(LIB)(td2q2d.o) \
$(LIB)(td3p1d.o) \
$(LIB)(td3p2c.o) \
$(LIB)(td3q1d.o) \
$(LIB)(td3q2c.o) \
$(LIB)(td3q2d.o) \
$(LIB)(td3r1d.o) \
$(LIB)(td3r2c.o) \
$(LIB)(tdai1d.o) \
$(LIB)(tdap1d.o) \
$(LIB)(tdap2c.o) \
$(LIB)(tdap3d.o) \
$(LIB)(tdaq1c.o) \
$(LIB)(tdaq2c.o) \
$(LIB)(tddlc1.o) \
$(LIB)(tdht10.o) \
$(LIB)(tdm3h1.o) \
$(LIB)(tdm3t1.o) \
$(LIB)(tdmq10.o) \
$(LIB)(tdmq21.o) \
$(LIB)(tdmt10.o) \
$(LIB)(tdmt21.o) \
$(LIB)(tdteq2.o) \
$(LIB)(tdthd2.o) \
$(LIB)(tdwach.o) \
$(LIB)(temper.o) \
$(LIB)(thcntr.o) \
$(LIB)(theaux.o) \
$(LIB)(thmass.o) \
$(LIB)(thraid.o) \
$(LIB)(thsecm.o) \
$(LIB)(tm2i1d.o) \
$(LIB)(tm2p1d.o) \
$(LIB)(tm2p1s.o) \
$(LIB)(tm2p1v.o) \
$(LIB)(tm2p2c.o) \
$(LIB)(tm2p2d.o) \
$(LIB)(tm2p2s.o) \
$(LIB)(tm2p3d.o) \
$(LIB)(tm2q1d.o) \
$(LIB)(tm2q2c.o) \
$(LIB)(tm2q2d.o) \
$(LIB)(tm2q2x.o) \
$(LIB)(tm2q2y.o) \
$(LIB)(tm3l2c.o) \
$(LIB)(tm3p1d.o) \
$(LIB)(tm3p2c.o) \
$(LIB)(tm3q1d.o) \
$(LIB)(tm3q2c.o) \
$(LIB)(tm3q2d.o) \
$(LIB)(tm3q2x.o) \
$(LIB)(tm3r1d.o) \
$(LIB)(tm3r2c.o) \
$(LIB)(tmap1d.o) \
$(LIB)(tmap1x.o) \
$(LIB)(tmap2c.o) \
$(LIB)(tmap2x.o) \
$(LIB)(tmap3d.o) \
$(LIB)(tmaq1c.o) \
$(LIB)(tmaq1x.o) \
$(LIB)(tmaq2c.o) \
$(LIB)(tmaq2x.o) \
$(LIB)(tmdlc1.o) \
$(LIB)(tmht10.o) \
$(LIB)(tncntr.o) \
$(LIB)(tnmass.o) \
$(LIB)(tnraid.o) \
$(LIB)(tnsecm.o) \
$(LIB)(tr2dcd.o) \
$(LIB)(tr2i1d.o) \
$(LIB)(tr2n1d.o) \
$(LIB)(tr2p1d.o) \
$(LIB)(tr2p1s.o) \
$(LIB)(tr2p1v.o) \
$(LIB)(tr2p2c.o) \
$(LIB)(tr2p2d.o) \
$(LIB)(tr2p2s.o) \
$(LIB)(tr2p3d.o) \
$(LIB)(tr2q1d.o) \
$(LIB)(tr2q2c.o) \
$(LIB)(tr2q2d.o) \
$(LIB)(tr2q2x.o) \
$(LIB)(tr2q2y.o) \
$(LIB)(tr3l2c.o) \
$(LIB)(tr3p1d.o) \
$(LIB)(tr3p2c.o) \
$(LIB)(tr3q1d.o) \
$(LIB)(tr3q2c.o) \
$(LIB)(tr3q2d.o) \
$(LIB)(tr3q2x.o) \
$(LIB)(tr3r1d.o) \
$(LIB)(tr3r2c.o) \
$(LIB)(trai1d.o) \
$(LIB)(trans.o) \
$(LIB)(trap1d.o) \
$(LIB)(trap1x.o) \
$(LIB)(trap2c.o) \
$(LIB)(trap2x.o) \
$(LIB)(trap3d.o) \
$(LIB)(traq1c.o) \
$(LIB)(traq1x.o) \
$(LIB)(traq2c.o) \
$(LIB)(traq2x.o) \
$(LIB)(trdlc1.o) \
$(LIB)(trht10.o) \
$(LIB)(trm3h1.o) \
$(LIB)(trm3t1.o) \
$(LIB)(trmq10.o) \
$(LIB)(trmq21.o) \
$(LIB)(trmt10.o) \
$(LIB)(trmt21.o) \
$(LIB)(trteq2.o) \
$(LIB)(trthd2.o) \
$(LIB)(trwach.o) \
$(LIB)(ts2i1d.o) \
$(LIB)(ts2n1d.o) \
$(LIB)(ts2p1d.o) \
$(LIB)(ts2p1s.o) \
$(LIB)(ts2p1v.o) \
$(LIB)(ts2p2c.o) \
$(LIB)(ts2p2d.o) \
$(LIB)(ts2p2s.o) \
$(LIB)(ts2p3d.o) \
$(LIB)(ts2q1d.o) \
$(LIB)(ts2q2c.o) \
$(LIB)(ts2q2d.o) \
$(LIB)(ts2q2x.o) \
$(LIB)(ts2q2y.o) \
$(LIB)(ts3l2c.o) \
$(LIB)(ts3p1d.o) \
$(LIB)(ts3p2c.o) \
$(LIB)(ts3q1d.o) \
$(LIB)(ts3q2c.o) \
$(LIB)(ts3q2d.o) \
$(LIB)(ts3q2x.o) \
$(LIB)(ts3r1d.o) \
$(LIB)(ts3r2c.o) \
$(LIB)(tsap1d.o) \
$(LIB)(tsap1x.o) \
$(LIB)(tsap2c.o) \
$(LIB)(tsap2x.o) \
$(LIB)(tsap3d.o) \
$(LIB)(tsaq1c.o) \
$(LIB)(tsaq1x.o) \
$(LIB)(tsaq2c.o) \
$(LIB)(tsaq2x.o) \
$(LIB)(tsdlc1.o) \
$(LIB)(tsht10.o) \
$(LIB)(tsm3h1.o) \
$(LIB)(tsm3t1.o) \
$(LIB)(tsmq10.o) \
$(LIB)(tsmq21.o) \
$(LIB)(tsmt10.o) \
$(LIB)(tsmt21.o) \
$(LIB)(tsteq2.o) \
$(LIB)(tsthd2.o) \
$(LIB)(tswach.o) \
$(LIB)(txdlc1.o)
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

