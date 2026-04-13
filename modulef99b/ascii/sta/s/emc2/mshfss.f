      subroutine mshfss (ibd)
c-----------------------------------------------------------------------
c     but: gener des fissure dans un maillages
c-----------------------------------------------------------------------
      integer ibd
      include 'emc2_commons.ins'
      integer i,ia,llst,un,deux
      fissur(0)=.true.
      if(ibd.ge.0) then
        un    = 1
        deux  = 2
      else
c       pour init (changer les nuref1 et 2 en pointeur sur la bd)
        un    = -1
        deux  = -2
      endif
      do 10 i=1,nbs
        work(i) = 0
10    continue
      do 100 ia=1,nba
        if( abs(refa(ia)).eq.ibd.or.ibd.le.0) then
          if(work(aretbd(1,ia)).eq.0)
     +         call mshfsm (un,ia,work(2*nbpmx+1),llst)
          if(work(aretbd(2,ia)).eq.0)
     +         call mshfsm (deux,ia,work(2*nbpmx+1),llst)
          work(aretbd(1,ia)) = 1
          work(aretbd(2,ia)) = 1
        endif
100   continue
c     on demarque les extremite des element de bd
      do 200 i=1,finbd3
       adp1(i) = abs(adp1(i))
       adp2(i) = abs(adp2(i))
200   continue
      fissur(0)=.false.
      end
