      subroutine  chrono(act,mem)
      integer act
      double precision mem(3)
c     simulation d'un chronometre
c     in:
c        act=0  init
c        act=1  on
c        act=2  off 
c     in/out:
c        mem(1)=cumul total
c        mem(2)=cumul partiel
c        mem(3)=nombre d'appels
c      usage  par exemple:
c      call chrono(init,m1)
c      call chrono(init,m2)
c      call chrono(on,m2)
c      call chrono(on,m1)
c      call chrono(off,m1)
c      call chrono(on,m1)
c      call chrono(off,m1)
c      call chrono(off,m2)
       double precision dinfo
       external dinfo
c---------------------------------------------------------------------
      integer init,on,off
      parameter(init=0,on=1,off=2)
      double precision  ft2
c
      if(act.eq.init)then
        mem(1)=0.d00
        mem(3)=0.d00
      elseif(act.eq.on)then                ! depart du chrono 
        mem(2)=dinfo('CPU')                ! mem(2)=temps depuis le depart de la tache 
        mem(3)=mem(3)+1.d00                ! un appel de plus a la routine  
      elseif(act.eq.off)then               ! arret du chrono et re-depart 
        ft2=dinfo('CPU')                   ! ft2=temps depuis le depart de la tache 
        mem(1) =mem(1)+ ft2-mem(2)         ! cumul total 
        mem(2)=ft2                         ! re_init cumul partiel 
      endif
      end
