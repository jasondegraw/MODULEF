      logical function verift()
 
c     elle verifie touts les domaines et les composantes
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external verifd,ligne
      logical verifd
      integer ligne
 
      integer ptdomn,ptcomp
 
c      print*,'verift:verification de toute la bd'
 
999   continue
      verift=.true.
c      print*,'verift:verification des composantes'
      ptcomp=comp
      call freel(link)
1     continue
      if(ptcomp.ne.nil)then
        if(car(car(ptcomp)).eq.nil)then
c          print*,'verift:suprime cellule vide de composante'
          comp=removx(car(ptcomp),comp)
          call back(car(ptcomp))
          ptcomp=comp
          goto 1
        endif
        link=ligne(car(car(ptcomp)),ptcomp,car(car(ptcomp)))
        call aligne(link)
        if(link.eq.nil)then
c          print*,'verift:apres ligne, link=nil, on recommence tout'
          goto 999
        endif
        call freel(link)
        ptcomp=cdr(ptcomp)
        goto 1
      endif
 
c      print*,'verift:verification des domaines'
c      print*,'verift:suprime  cellule vide de domaine'
      sdomn=removx(nil,sdomn)
      ptdomn=sdomn
2     continue
      if(ptdomn.ne.nil)then
        verift=verift.and.verifd(ptdomn)
        ptdomn=cdr(ptdomn)
        goto 2
      endif
      end
