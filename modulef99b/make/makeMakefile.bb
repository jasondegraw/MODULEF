#!/bin/sh
# $1:  nom du directory a compile 
# $2:  ou est le directory a compile 
# $3:  ou est le make file depend de la machine 
# $4:  repertoire ou sont les sources ($ms)
# $5:  liste des procedures
#   cree le Makefile  pour la lib $1
dir=$3
cd $4/$1
echo '.SUFFIXES: .a .f .c .o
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
             echo  -- erreur compile de : $(sourceDir)/$< ;       fi'
echo '$(LIB): $(CompileDir) \' 
cat $5 | sed -e 's/\.[fc]/.o/' -e 's#^.*$#$(LIB)(&) \\#' -e '$s/ \\//'
echo '	cd $(CompileDir);$(AR) $(ARFLAGS) $@ *.o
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
'  
   grep  '^#include *"' `awk '{printf"%s ",$1}' $5` |grep -v "/"|sed 's/"/:/g' > /tmp/make1.$$ 
   if [ -s /tmp/make1.$$ ]
   then awk -F: '{print $3}' /tmp/make1.$$ |sort -u > /tmp/make.$$
        for i in `cat /tmp/make.$$`
        do if [ -f $4/include/$i ]
          then grep $i /tmp/make1.$$ >> /tmp/make2.$$
          fi
        done
        < /tmp/make2.$$ sort -u |\
              awk -f $3/tri.awk |\
              grep -v '^$' > /tmp/make1.$$
        if [ -s /tmp/make1.$$ ]
        then awk  '{printf("%s",$1) ;\
                    for(i=3;i<=NF;i++) printf("../include/%s ",$i);\
                    printf("\n\ttouch $@\n")}' /tmp/make1.$$
        fi 
        \rm -f /tmp/make2.$$ /tmp/make1.$$ /tmp/make.$$ 
   else grep  -i "^ *include *\'" `awk '{printf"%s ",$1}' $5` |grep -v \'/ |sed s/\'/' '/g >/tmp/make1.$$
        if [ -s /tmp/make1.$$ ]
        then awk '{print $3}' /tmp/make1.$$ |sort -u  > /tmp/make.$$
             for i in `cat /tmp/make.$$`
             do if [ -f $4/include/$i ]
                then grep $i /tmp/make1.$$ >> /tmp/make2.$$
                fi
             done
             < /tmp/make2.$$ sort -u |\
                   awk -f $3/tri.awk |\
                   grep -v '^$' > /tmp/make1.$$
             if [ -s /tmp/make1.$$ ]
             then awk  '{printf("%s",$1) ;\
                         for(i=3;i<=NF;i++) printf("../include/%s ",$i);\
                         printf("\n\ttouch $@\n")}' /tmp/make1.$$
             fi 
             \rm -f /tmp/make2.$$ /tmp/make1.$$ /tmp/make.$$
        fi
   fi
   exit 0


