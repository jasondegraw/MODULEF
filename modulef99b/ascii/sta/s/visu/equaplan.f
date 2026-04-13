      subroutine equaplan
c     calcul l'equation du plan a partir des 4/3 coefs en pile stktxt
       include 'td2d.ins'
       include 'lgparam.ins'
      external lgqnu
      real lgqnu
      external pticod
      integer pticod
c ======================================================================
      integer i,l,status

        
c      print*,'equaplan',pstktx,(lstktx(i),i=1,4)
      call bonoff(pticod(equa_plan_coupe),.false.)
      do i=1,dimfen(fmark)+1
        l=lstktx(i)
        if(l.gt.0)then
c          print*,'coef',i,' :  "',stktxt(i)(1:l),'"'
          status=ok
          planco(i,fmark)=lgqnu(stktxt(i)(1:l),status,outfil)
          if(status.ne.0)then
            call instxt(outfil,'ERREUR: EQUAPLAN: VALEUR ERRONEE: "'    #FR
c           call instxt(outfil,'ERREUR: EQUAPLAN: WRONG VALUE "'        #GB
     +             // stktxt(i)(1:l)//'"')
            call dring
            planco(i,fmark)=0.
          endif
        else
          planco(i,fmark)=0.
        endif
      enddo
      pstktx=0
      call normpl(fmark) ! normalise l'equation du plan 
      call aff_equa(pticod(equa_plan))
      call aff_equa(outfil)
      end
