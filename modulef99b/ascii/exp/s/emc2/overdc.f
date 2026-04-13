      subroutine overdc(iad)
      integer iad
c
c     teste si les elements du support bd(*,iad) qui sont dans la liste
c     nuref(iad) se superposent, on detruit ceux qui se superposent
c     les supports sont soit des droites soit des arcs.
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external atang2
      real atang2
      integer pt1,pt2,i,j
      real a1i,a2i,a1j,a2j,p1(2),p2(2),q1(2),q2(2)
      real eps2
 
      eps2=eps*eps
      eps2=eps
      if(bd(0,iad).eq.droite)then
c       les elements sont des segments
        pt1=nuref(gauche,iad)
10      continue
        if(pt1.ne.nil)then
           i=car(pt1)
           if(bd(0,i).ne.segmen)then
             if(bd(0,i).ne.vide)then
               call scrtch('OVERBD:ERREUR MAUVAIS TYPE')
               print*,'OVERBD:ERREUR MAUVAIS TYPE POUR I',bd(0,i)
             endif
             pt1=cdr(pt1)
             goto 10
           endif
           p1(1)=bd(1,i)
           p1(2)=bd(2,i)
           p2(1)=bd(3,i)
           p2(2)=bd(4,i)
           pt2=cdr(pt1)
20         continue
           if(pt2.ne.nil)then
             j=car(pt2)
             if(bd(0,j).ne.segmen)then
               if(bd(0,j).ne.vide)then
                 call scrtch('OVERBD:ERREUR MAUVAIS TYPE')
                 print*,'OVERBD:ERREUR MAUVAIS TYPE POUR J',bd(0,j)
               endif
               pt2=cdr(pt2)
               goto 20
             endif
             q1(1)=bd(1,j)
             q1(2)=bd(2,j)
             q2(1)=bd(3,j)
             q2(2)=bd(4,j)
c            teste si bd(*,i) et bd(*,j) se superposent
c                     est ce que q1 est entre p1 et p2 ?
             if((p1(1)-q1(1))*(p2(1)-q1(1))+(p1(2)-q1(2))*(p2(2)-q1(2))
     +         .lt.-eps2
c                     est ce que q2 est entre p1 et p2 ?
     +      .or.(p1(1)-q2(1))*(p2(1)-q2(1))+(p1(2)-q2(2))*(p2(2)-q2(2))
     +         .lt.-eps2)then
               print*,'SUPERPOSITION, ON ANNULE ELEMENT',j
               print*,'I=',i,' TYPE=',bd(0,i),'  P1=',p1,' P2=',p2
               print*,'J=',j,' TYPE=',bd(0,j),'  Q1=',q1,' Q2=',q2
               print*,'SUPPORT:DROITE='
     +               ,bd(0,iad),bd(1,iad),bd(2,iad),bd(3,iad)
               call scrtch('SUPERPOSITION, ON ANNULE ELEMENT J')
               call thick(epais)
               call draw(bd(0,j))
               call thick(mince)
               bd(0,j)=vide
c               pause
             endif
c                     est ce que p1 est entre q1 et q2 ?
             if((q1(1)-p1(1))*(q2(1)-p1(1))+(q1(2)-p1(2))*(q2(2)-p1(2))
     +         .lt.-eps2
c                     est ce que p2 est entre q1 et q2 ?
     +      .or.(q1(1)-p2(1))*(q2(1)-p2(1))+(q1(2)-p2(2))*(q2(2)-p2(2))
     +         .lt.-eps2)then
               print*,'SUPERPOSITION, ON ANNULE ELEMENT', j
               print*,'I=',i,' TYPE=',bd(0,i),'  P1=',p1,' P2=',p2
               print*,'J=',j,' TYPE=',bd(0,j),'  Q1=',q1,' Q2=',q2
               print*,'SUPPORT:DROITE='
     +               ,bd(0,iad),bd(1,iad),bd(2,iad),bd(3,iad)
               call scrtch('SUPERPOSITION, ON ANNULE ELEMENT J')
               call thick(epais)
               call draw(bd(0,j))
               call thick(mince)
               bd(0,j)=vide
c               pause
             endif
c            les segments sont ils egaux ?
             if(abs(p1(1)-q1(1)).le.eps.and.abs(p1(2)-q1(2)).le.eps.and.
     +          abs(p2(1)-q2(1)).le.eps.and.abs(p2(2)-q2(2)).le.eps
     +          .or.
     +          abs(p1(1)-q2(1)).le.eps.and.abs(p1(2)-q2(2)).le.eps.and.
     +          abs(p2(1)-q1(1)).le.eps.and.abs(p2(2)-q1(2)).le.eps)then
               print*,'EGALITEE, ON ANNULE ELEMENT', j
               print*,'I=',i,' TYPE=',bd(0,i),'  P1=',p1,' P2=',p2
               print*,'J=',j,' TYPE=',bd(0,j),'  Q1=',q1,' Q2=',q2
               print*,'SUPPORT:DROITE='
     +               ,bd(0,iad),bd(1,iad),bd(2,iad),bd(3,iad)
               call scrtch('EGALITEE, ON ANNULE ELEMENT J')
               call thick(epais)
               call draw(bd(0,j))
               call thick(mince)
               bd(0,j)=vide
c               pause
             endif
             pt2=cdr(pt2)
             goto 20
           endif
           pt1=cdr(pt1)
           goto 10
        endif
      elseif(bd(0,iad).gt.point)then
c       les elements sont des arcs
        pt1=nuref(gauche,iad)
1       continue
        if(pt1.ne.nil)then
           i=car(pt1)
           if(bd(0,i).ne.arc)then
             if(bd(0,i).ne.vide)then
               call scrtch('OVERBD:ERREUR MAUVAIS TYPE')
               print*,'OVERBD:ERREUR MAUVAIS TYPE POUR I',bd(0,i)
             endif
             pt1=cdr(pt1)
             goto 1
           endif
           a1i=atang2(bd(4,i)-bd(2,i),bd(3,i)-bd(1,i))
           if(bd(5,i).gt.0.)then
             a2i=a1i+bd(5,i)
           else
             a1i=a1i+bd(5,i)
             if(a1i.lt.0.)then
               a1i=a1i+2.*pi
             endif
             a2i=a1i-bd(5,i)
           endif
           pt2=cdr(pt1)
2          continue
           if(pt2.ne.nil)then
             j=car(pt2)
             if(bd(0,j).ne.arc)then
               if(bd(0,j).ne.vide)then
                 call scrtch('OVERBD:ERREUR MAUVAIS TYPE')
                 print*,'OVERBD:ERREUR MAUVAIS TYPE POUR J',bd(0,j)
               endif
               pt2=cdr(pt2)
               goto 2
             endif
             a1j=atang2(bd(4,j)-bd(2,j),bd(3,j)-bd(1,j))
             if(bd(5,j).gt.0.)then
               a2j=a1j+bd(5,j)
             else
               a1j=a1j+bd(5,j)
               if(a1j.lt.0.)then
                 a1j=a1j+2.*pi
               endif
               a2j=a1j-bd(5,j)
             endif
             if(a2i.ge.2.*pi.and.a2j.lt.2.*pi)then
               a1j=a1j+2.*pi
               a2j=a2j+2.*pi
             endif
c            ici on va de a1i a a2i dans le sens positif (2*pi > a1i > 0
c                          a2i peut etre >2*pi
c            ici on va de a1j a a2j dans le sens positif
c            teste si bd(*,i) et bd(*,j) se superposent
c                      est ce que a1j est entre a1i et a2i ?
             if(a1j.gt.a1i+epsilo.and.a1j.lt.a2i-epsilo.or.
c                      est ce que a2j est entre a1i et a2i ?
     +          a2j.gt.a1i+epsilo.and.a2j.lt.a2i-epsilo.or.
c                      est ce que a1i est entre a1j et a2j ?
     +          a1i.gt.a1j+epsilo.and.a1i.lt.a2j-epsilo.or.
c                      est ce que a2i est entre a1j et a2j ?
     +          a2i.gt.a1j+epsilo.and.a2i.lt.a2j-epsilo
     +        )then
               print*,'SUPERPOSITION, ON ANNULE ELEMENT', j
               print*,  'I=',i,' TYPE=',bd(0,i),'  A1I=',a1i,' A2I=',a2i
     +            ,'     J=',j,' TYPE=',bd(0,j),'  A1J=',a1j,' A2J=',a2j
               print*,'SUPPORT:CERCLE=',bd(0,iad),bd(1,iad),bd(2,iad)
               call scrtch('SUPERPOSITION, ON ANNULE ELEMENT J')
               call thick(epais)
               call draw(bd(0,j))
               call thick(mince)
               bd(0,j)=vide
c               pause
             endif
c            les arcs sont ils egaux ?
             if(abs(a1j-a1i).le.epsilo.and.abs(a2j-a2i).le.epsilo)then
               print*,'EGALITEE, ON ANNULE ELEMENT', j
               print*,  'I=',i,' TYPE=',bd(0,i),'  A1I=',a1i,' A2I=',a2i
     +            ,'     J=',j,' TYPE=',bd(0,j),'  A1J=',a1j,' A2J=',a2j
               print*,'SUPPORT:CERCLE=',bd(0,iad),bd(1,iad),bd(2,iad)
               call scrtch('EGALITEE, ON ANNULE ELEMENT J ')
               call thick(epais)
               call draw(bd(0,j))
               call thick(mince)
               bd(0,j)=vide
c               pause
             endif
             pt2=cdr(pt2)
             goto 2
           endif
           pt1=cdr(pt1)
           goto 1
        endif
      endif
      return
      end
