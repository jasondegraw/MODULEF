      integer function pkdomn(ptcomp,pttbd)
      integer ptcomp,pttbd
c
c     pkdomn=pointeur sur domaine contenant la composante ptcomp ou
c     l'element interieur pttbd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer ptdomn,pt1
 
c      print*,'pkdomn:on recherche la composante ptcomp=',ptcomp
      pkdomn=nil
      ptdomn=sdomn
c     parcourt des sous domaines (ptdomn)
1001  continue
      if(ptdomn.ne.nil)then
        pt1=cdr(car(ptdomn))
c       parcourt des composantes
1002    continue
        if(pt1.ne.nil)then
          if(car(pt1).eq.ptcomp)then
            pkdomn=ptdomn
            return
          endif
          pt1=cdr(pt1)
          goto 1002
        endif
 
c       domaine suivant
        ptdomn=cdr(ptdomn)
        goto 1001
      endif
c      print*,'pkdomn: la composante',ptcomp
c     +       ,' n''appartient a aucun sous domaine'
c      print*,'pkdomn: recherche de l''element interieur',pttbd
      pkdomn=nil
      ptdomn=sdomn
c     parcourt des sous domaines (ptdomn)
2001  continue
      if(ptdomn.ne.nil)then
        pt1=cdr(car(car(ptdomn)))
c       parcourt des elements interieurs
2002    continue
        if(pt1.ne.nil)then
          if(car(pt1).eq.pttbd)then
            pkdomn=ptdomn
            return
          endif
          pt1=cdr(pt1)
          goto 2002
        endif
 
c       domaine suivant
        ptdomn=cdr(ptdomn)
        goto 2001
      endif
 
c      print*,'pkdomn:l''element',pttbd,' n''est interieur a aucun'
c     +      ,' sous domaine'
      return
      end
