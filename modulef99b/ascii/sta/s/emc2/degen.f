      subroutine degen(iadr)
      integer iadr
 
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      integer pt,preced
 
c     ellimination des degenerescences de bd(*,iadr)
      if(iadr.ne.nul)then
       if(bd(0,iadr).eq.arc)then
         if(abs(bd(5,iadr)).gt.2.*pi)then
           bd(5,iadr)=mod(bd(5,iadr),2.*pi)
         endif
         if(abs(bd(5,iadr)).le.epsilo)then
           bd(5,iadr)=2.*pi
         endif
         if(sqrt((bd(1,iadr)-bd(3,iadr))**2
     +       +   (bd(2,iadr)-bd(4,iadr))**2).lt.eps)then
c           call scrtch('degen:arc  degenere')
           print*,'degen:  R  =',
     +     sqrt((bd(1,iadr)-bd(3,iadr))**2+(bd(2,iadr)-bd(4,iadr))**2)
           bd(0,iadr)=vide
         elseif(abs(abs(bd(5,iadr))-2.*pi).le.epsilo)then
c           arc ferme on force 4 noeuds
            nbnode(iadr)=max(nbnode(iadr),4)
         elseif(abs(bd(5,iadr)).ge.pi-epsilo)then
c           arc d'angle > pi on force 3 noeuds
            nbnode(iadr)=max(nbnode(iadr),3)
         endif
       elseif(bd(0,iadr).gt.point) then
         if(bd(0,iadr).lt.1/infini)then
c            call scrtch('degen:cercle degenere')
            print*,'DEGEN:CERCLE DEGENERE: R=',bd(0,iadr)
            bd(0,iadr)=vide
         endif
       elseif(bd(0,iadr).eq.segmen)then
         nbnode(iadr)=max(nbnode(iadr),2)
c        teste si longueur trop petite
         if(sqrt((bd(1,iadr)-bd(3,iadr))**2
     +       +   (bd(2,iadr)-bd(4,iadr))**2).lt.eps)then
c           call scrtch('degen: segment degenere')
           print*,'DEGEN: SEGMENT DEGENERE:   L =',
     +     sqrt((bd(1,iadr)-bd(3,iadr))**2+(bd(2,iadr)-bd(4,iadr))**2)
           bd(0,iadr)=vide
         endif
       elseif(bd(0,iadr).eq.spline)then
         bd(1,iadr)=length(int(bd(2,iadr)))
         if(bd(1,iadr).eq.1.)then
c           call scrtch('degen:un seul point de definition pour la'
c     $              // ' spline')
           bd(0,iadr)=vide
         else
           pt=bd(2,iadr)
           preced=nil
1          continue
           if(pt.ne.nil)then
c            teste si 2 points consecutifs sont confondus
             if(preced.ne.nil)then
               if(    abs(bd(1,car(preced))-bd(1,car(pt))).le.eps
     +           .and.abs(bd(2,car(preced))-bd(2,car(pt))).le.eps)then
c                ellimine pt
                 cdr(preced)=cdr(pt)
                 pt=cdr(pt)
                 goto 1
               endif
             endif
             preced=pt
             pt=cdr(pt)
             goto 1
           endif
         endif
       endif
      endif
      return
      end
