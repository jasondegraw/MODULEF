      subroutine  chrono(act,mem)
      integer act
      double precision mem(3)
c     simulation d'un chronometre (memorise dans mem)
c     in:
c        act=0  init
c        act=1  on
c        act=2  off
c     in/out:
c        mem(1)=temps total (somme des partiels)
c        mem(2)=temps partiel  entre "on" et "off"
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
c
c----------------------------------------------------------------------
      integer*2 t1(3),t2(3)
      double precision  ft2
      integer init,on,off
      parameter(init=0,on=1,off=2)
c
c
      if(act.eq.init)then
        mem(1)=0.d00
        mem(2)=0.d00
        mem(3)=0.d00
      elseif(act.eq.on)then     
c           { depart du chrono }
        call proc1_$get_cput(t1)         
c            { t1=temps depuis le depart de la tac
        mem(3)=mem(3)+1.d00              
c            { un appel de plus a la routine  }
        call cal_$float_clock(t1,mem(2)) 
c            { conversion en real*8 de t1 dans mem
      elseif(act.eq.off)then             
c            { arret du chrono et re-depart }
        call proc1_$get_cput(t2)         
c            { t2=temps depuis le depart de la tac
        call cal_$float_clock(t2,ft2)    
c            { conversion en real*8 de t2 dans ft2
        mem(2)=ft2-mem(2)                
c            { partiel }
        mem(1)=mem(1)+ mem(2)            
c            { total des partiels }
      endif
      end
