      integer function gecran(act)
      integer act
c
      save
c
c     actions de gestion de l'ecran (menu 2)(a droite)
c
      include 'emc2_commons.ins'
c
c
      external anal2,genera
      integer anal2,genera
c
c       integer pile(64),debutg,sizpil,ppile
 
       real pnt(0:3,2),dx,dy,cx,cy,pmin(2),pmax(2)
       real mmx,mmy,fx,fy,hx,hy,mx,my,dmx,dmy,rr,alpha,aa
       integer pt,numn
c      case marquees
       integer mkcas1,i
       logical ffac
c
       gecran=0
       if(act.eq.0)then
c        action vide
         return
       elseif(act.lt.0)then
         print*,'INITIALISATION DE GECRAN'
c-old         ppile=1
c-old         pile(ppile)=1
c-old         debutg=1
c-old         sizpil=64
         pt=0
         pnt(0,1)=0.
         pnt(0,2)=0.
         mkcas1=1
         numn=2
         call inqfac(ffac)
c        initialisation de genera
         i=anal2 (genera,0)
         return
       elseif(act.eq.999)then
c        action speciale d'appel du niveau superieur (2) genera
c         print*,' gecran appel genera avec:',vlmenu
c     +    ,' et ppile=',ppile,' et pile(ppile)=',pile(ppile)
          i=anal2 (genera,vlmenu)
c          if(i.ne.-1) i= anal2 (genera,0)
c         i=anal2(pile,debutg,genera,sizpil,ppile,lireg2,vlmenu)
c         print*,'gecran retour de genera avec ppile=',ppile,
c     +   ' et pile(ppile)=',pile(ppile)
         return
       endif
 
c       print*,'gecran, action numero:',act
       goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14),act
       call scrtch('GECRAN:ERREUR SYSTEM, ACTION ERRONEE')
       print*,'ERREUR:GECRAN ACTION ERRONEE',act
       return
 
1      continue
c        zoomp, on met le rectangle designe pleine fenetre
         pmin(1)=min(pnt(1,1),pnt(1,2))
         pmin(2)=min(pnt(2,1),pnt(2,2))
         pmax(1)=max(pnt(1,1),pnt(1,2))
         pmax(2)=max(pnt(2,1),pnt(2,2))
         if(pmax(1)-pmin(1).lt.eps .or.
     +      pmax(2)-pmin(2).lt.eps )then
            call scrtch('RECTANGLE INCORRECT')
            return
         endif
c        rendre ce rectangle de memes proportions que la fenetre
         mmx=(pmin(1)+pmax(1))/2.
         mmy=(pmin(2)+pmax(2))/2.
         fx =(fentre(2)-fentre(1))/2.
         fy =(fentre(4)-fentre(3))/2.
         mx =(pmax(1)-pmin(1))/2.
         my =(pmax(2)-pmin(2))/2.
         if(mx.ne.0.)then
           hx=fx/mx
         else
           hx=fx
         endif
         hy=hx
         if(fy.lt.my*hy)then
           if(my.ne.0.)then
             hy=fy/my
           else
             my=1.
           endif
           hx=hy
         endif
         if(hx.eq.0..or.hy.eq.0.)then
           hx=1.
           hy=1.
         endif
         masque(1)=mmx-fx/hx
         masque(2)=mmx+fx/hx
         masque(3)=mmy-fy/hy
         masque(4)=mmy+fy/hy
         echel=hx
         call afetat
         return
 
2      continue
c        zoomm, on met la fentre dans le rectangle designe
         pmin(1)=min(pnt(1,1),pnt(1,2))
         pmin(2)=min(pnt(2,1),pnt(2,2))
         pmax(1)=max(pnt(1,1),pnt(1,2))
         pmax(2)=max(pnt(2,1),pnt(2,2))
         if(pmax(1)-pmin(1).lt.eps .or.
     +      pmax(2)-pmin(2).lt.eps )then
            call scrtch('RECTANGLE INCORRECT')
            return
         endif
c        rendre ce rectangle de memes proportions que la fenetre
         mmx=(pmin(1)+pmax(1))/2.
         mmy=(pmin(2)+pmax(2))/2.
         mx =(pmax(1)-pmin(1))/2.
         my =(pmax(2)-pmin(2))/2.
         dmx=(masque(2)-masque(1))/2.
         dmy=(masque(4)-masque(3))/2.
         if(mx.eq.0.)then
           mx=1.
         endif
         hx=dmx/mx
         hy=hx
         if(dmy.lt.my*hy)then
           if(my.eq.0.)my=1.
           hy=dmy/my
           hx=hy
         endif
         masque(1)=mmx-dmx*hx
         masque(2)=mmx+dmx*hx
         masque(3)=mmy-dmy*hy
         masque(4)=mmy+dmy*hy
         if(hx.eq.0.)hx=1.
         echel=echel/hx
         call afetat
         return
 
3      continue
c        translation
         dx=pnt(1,1)-pnt(1,2)
         dy=pnt(2,1)-pnt(2,2)
         masque(1)=masque(1)+dx
         masque(2)=masque(2)+dx
         masque(3)=masque(3)+dy
         masque(4)=masque(4)+dy
         return
 
4      continue
c        echelle
         echel=numer
         if(echel.eq.0.)echel=1.
         dx=(fentre(2)-fentre(1))/echel
         dy=(fentre(4)-fentre(3))/echel
         cx=(masque(1)+masque(2))/2.
         cy=(masque(3)+masque(4))/2.
         masque(1)=cx-dx/2.
         masque(2)=cx+dx/2.
         masque(3)=cy-dy/2.
         masque(4)=cy+dy/2.
         call afetat
         return
 
5      continue
c        push_p
         pt=min(pt+1,2)
         pnt(1,pt)=bd(1,adr)
         pnt(2,pt)=bd(2,adr)
         return
 
6      continue
c        push_coord
         pt=min(pt+1,2)
         pnt(1,pt)=x
         pnt(2,pt)=y
         call ligh3(-1,-1,coloro)
         call draw(pnt(0,pt))
         return
 
7      continue
c        c_masque (defini le centre du masque)
         dx=pnt(1,1)-(masque(1)+masque(2))/2.
         dy=pnt(2,1)-(masque(3)+masque(4))/2.
         masque(1)=masque(1)+dx
         masque(2)=masque(2)+dx
         masque(3)=masque(3)+dy
         masque(4)=masque(4)+dy
         return
 
8      continue
c        init
         pt=0
         if(numenu.eq.numn)then
           call menumk(numn,mkcas1,unmark)
         endif
         return
 
9      continue
c        refresh
         if(.not.ffac)then
c          tektro ou device sans effacement selectif
           call clean
c          affichage des menus et des differents cadres
           call afmenu(0)
c          affichage de la zone reservee
           call afetat
           call afcalc
         else
           call noirci(fentre)
         endif
         call masqu2(masque(1),masque(2),masque(3),masque(4))
         call affich
         call menumk(numn,mkcas1,unmark)
         return
 
10     continue
c        push_masque
         ptmsq=ptmsq+1
         if(ptmsq.gt.mxmsq)then
           ptmsq=0
         endif
         pmsq(1,ptmsq)=masque(1)
         pmsq(2,ptmsq)=masque(2)
         pmsq(3,ptmsq)=masque(3)
         pmsq(4,ptmsq)=masque(4)
         return
 
11     continue
c        pull masque
         ptmsq=ptmsq-1
         if(ptmsq.lt.0)then
           ptmsq=mxmsq
         endif
         masque(1)=pmsq(1,ptmsq)
         masque(2)=pmsq(2,ptmsq)
         masque(3)=pmsq(3,ptmsq)
         masque(4)=pmsq(4,ptmsq)
         hx=(masque(2)-masque(1))
         if(hx.eq.0.)then
           masque(2)=masque(1)+1.
           hx=1.
         endif
         echel=(fentre(2)-fentre(1))/hx
         call afetat
         return
 
12     continue
c      voir_auto
c      min
       pnt(1,1)=infini
       pnt(2,1)=infini
c      max
       pnt(1,2)=-infini
       pnt(2,2)=-infini
       if(appli.eq.apli3) then
        pnt(1,1) = msqoto(1)
        pnt(1,2) = msqoto(2)
        pnt(2,1) = msqoto(3)
        pnt(2,2) = msqoto(4)
       else
       do 1200 i=1,ptbd
         if(bd(0,i).ge.0.)then
c          point ou cercle
           if(bd(0,i).eq.point)then
             rr=0.
           else
             rr=bd(0,i)
           endif
           if(appli.ne.const)then
             rr=0.
           endif
           pnt(1,1)=min(pnt(1,1),bd(1,i)-rr)
           pnt(1,2)=max(pnt(1,2),bd(1,i)+rr)
           pnt(2,1)=min(pnt(2,1),bd(2,i)-rr)
           pnt(2,2)=max(pnt(2,2),bd(2,i)+rr)
         elseif(bd(0,i).eq.segmen)then
           pnt(1,1)=min(pnt(1,1),bd(1,i),bd(3,i))
           pnt(1,2)=max(pnt(1,2),bd(1,i),bd(3,i))
           pnt(2,1)=min(pnt(2,1),bd(2,i),bd(4,i))
           pnt(2,2)=max(pnt(2,2),bd(2,i),bd(4,i))
         elseif(bd(0,i).eq.arc)then
           dx=bd(3,i)-bd(1,i)
           dy=bd(4,i)-bd(2,i)
           alpha=bd(5,i)
           do 1201 aa=0.,1.,0.25
             fx=bd(1,i)+dx*cos(alpha*aa) - dy*sin(alpha*aa)
             fy=bd(2,i)+dx*sin(alpha*aa) + dy*cos(alpha*aa)
             pnt(1,1)=min(pnt(1,1),fx)
             pnt(1,2)=max(pnt(1,2),fx)
             pnt(2,1)=min(pnt(2,1),fy)
             pnt(2,2)=max(pnt(2,2),fy)
1201       continue
         endif
1200   continue
       endif
c      on se prend une petite marge
       aa=0.05
       pnt(1,1)=pnt(1,1)-aa*(pnt(1,2)-pnt(1,1))
       pnt(1,2)=pnt(1,2)+aa*(pnt(1,2)-pnt(1,1))
       pnt(2,1)=pnt(2,1)-aa*(pnt(2,2)-pnt(2,1))
       pnt(2,2)=pnt(2,2)+aa*(pnt(2,2)-pnt(2,1))
c      calcul de la boite de travail et du eps
       call qboite
c      on se rebranche sur zoom+
       goto 1
 
13     continue
c        push
         ptmsq=ptmsq+1
         if(ptmsq.gt.mxmsq)then
           ptmsq=0
         endif
         masque(1)=pmsq(1,ptmsq)
         masque(2)=pmsq(2,ptmsq)
         masque(3)=pmsq(3,ptmsq)
         masque(4)=pmsq(4,ptmsq)
         hx=(masque(2)-masque(1))
         if(hx.eq.0.)then
           masque(2)=masque(1)+1.
           hx=1.
         endif
         echel=(fentre(2)-fentre(1))/hx
         call afetat
         return
 
14       continue
c        mark1
         if(numenu.eq.numn)then
           mkcas1=nucase
           call menumk(numn,mkcas1,vmark)
         endif
         return
 
       end
