      integer function calcul(act)
      integer act
c                       calculette
 
      save
 
c       actions pour calculette
c
      include 'emc2_commons.ins'
c
      external dtp1xx,dtc1c2,atang2,longsp
      real     dtp1xx,dtc1c2,atang2,longsp
 
c      pour calculette
       real accu
       integer nuchif,deci
c
c     mxval=taille de la pile d'evaluation des expressions
      integer mxval
      parameter(mxval=100)
c     pile d'evaluation
      double precision rstk(mxval)
      integer ptstk
c     mxoper = taille de la pile des operateurs
      integer mxoper
      parameter(mxoper=100)
c      pile des operateurs
      integer oper(mxoper),ptoper
c     compte des parametres d'une fonction
      integer cparam(mxoper)
      integer op,iex,ii,is
      integer ex
 
      real res(0:5),savx,savy,p1(0:2),p2(0:2),d1(0:3),d2(0:3)
      integer savadr
 
       calcul=0
       if(act.eq.0)then
c        action vide
         return
       elseif(act.lt.0)then
         print*,'INITIALISATION DE CALCULETTE'
         ptoper=0
         ptstk=0
         nuchif=0
         deci=0
         accu=0.
         ex=0
         iex=1
         numer=0.
         return
       endif
       if(act.gt.100)then
c        erreurs
         if(act.eq.101)then
           call scrtch('ERREUR IL MANQUE UNE PARENTHESE...')
         else
           call scrtch('ERREURE INCONNUE.....................')
         endif
         return
       endif
       goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,23
     +     ,24,25,26,27,28)
     +   ,act
       call scrtch('CALCULETTE:ERREUR SYSTEME,ACTION ERRONNEE')
       print*,'ERREUR:CALCULETTE,ACTION ERRONNEE',act
       return
1      continue
c     [debut_nombre]
         ex = 0
         iex = 1
         nuchif=0
         deci=0
         accu=0.
         nuchif=0
       return
2      continue
c        push_chiffre
         nuchif=nuchif+1
         if(deci.eq.0)then
           accu=10.*accu+float(vlmenu-9000)
         elseif(deci.eq.1)then
           accu=accu+float(vlmenu-9000)/(10.**nuchif)
         else
           ex=10*ex+float(vlmenu-9000)
         endif
         numer=accu*(10.**(iex*ex))
         call afcalc
         return
 
3      continue
c        pt_deci
         nuchif=0
         deci=1
         return
 
4      continue
c        clear
         nuchif=0
         deci=0
         accu=0.
         iex=1
         ex=0
         numer=0.
         call afcalc
         return
 
5      continue
c        mauvaise_sortie
        call scrtch('VOUS NE SORTIREZ DE LA CALCULETTE QU''EN TAPANT =')
         return
 
6      continue
c        raz
         ptoper=0
         ptstk=0
         return
 
7      continue
c        exposante d'un nombre
         deci=2
         return
 
8      continue
c        plus2
         rstk(ptstk-1)=rstk(ptstk-1)+rstk(ptstk)
         goto 999
 
9      continue
c        moins2
         rstk(ptstk-1)=rstk(ptstk-1)-rstk(ptstk)
         goto 999
 
10     continue
c        mul2
         rstk(ptstk-1)=rstk(ptstk-1)*rstk(ptstk)
         goto 999
 
11     continue
c        div2
         if(rstk(ptstk).ne.0.)then
           rstk(ptstk-1)=rstk(ptstk-1)/rstk(ptstk)
         else
           call scrtch('DIVISION PAR ZERO')
         endif
         goto 999
 
12     continue
c        moins exp
         iex=-1
         return
 
13     continue
c        moins1
         rstk(ptstk)=-rstk(ptstk)
         goto 1000
 
14     continue
c        exponentiel2
         if(dint(rstk(ptstk))-rstk(ptstk).eq.0.d0)then
c          puissance entiere
           rstk(ptstk-1)=rstk(ptstk-1)**(int(rstk(ptstk)))
         else
c          puissance real
           if(rstk(ptstk-1).lt.0.d0)then
             call scrtch(' ATTENTION NOMBRE < 0 A UNE PUISSANCE REELLE')
             rstk(ptstk-1)=abs(rstk(ptstk-1))
           endif
           rstk(ptstk-1)=rstk(ptstk-1)**rstk(ptstk)
         endif
         goto 999
 
15     continue
c        constante
         ex = 0
         iex = 1
         nuchif=0
         deci=0
         accu=0.
         ptstk=ptstk+1
         rstk(ptstk)=numer
         return
 
16     continue
c        valeur de id predefinis
         ptstk=ptstk+1
         if(vlmenu.eq.9990)then
c          pi
           numer=3.141592653
         elseif(vlmenu.eq.9991)then
c          yes
           numer=0.
         elseif(vlmenu.eq.9992)then
c          no
           numer=-1.
         endif
         rstk(ptstk)=numer
         goto 1000
 
17     continue
c         print*,'qnufonction',oper(ptoper),' ptstk=',ptstk
         if(ptoper.lt.1)then
           call scrtch('CALCULETTE:MANQUE OPERATEUR')
           print*,'CALCULETTE:MANQUE OPERATEUR',ptoper
           return
         elseif(cparam(ptoper).lt.1)then
           call scrtch('CALCULETTE:MANQUE LES ARGUMENTS DE LA FONCTION')
           print*,'CALCULETTE:MANQUE LES ARGUMENTS DE LA FONCTION'
     +           ,cparam(ptoper)
           return
         endif
         op=oper(ptoper)
         ptoper=ptoper-1
         goto(171,172,173,174,175,176,177,178,179,1700,1701,1702,1703
     +       ,1704,1705,1706),op-9500
         call scrtch('CALCULETTE:ERREUR FONCTION INCONNU')
         print*,'CALCULETTE:ERREUR FONCTION INCONNU',op
         goto 17000
 
171      continue
           rstk(ptstk)=sin(rstk(ptstk))
           is=1
           goto 17000
172      continue
           rstk(ptstk)=cos(rstk(ptstk))
           is=1
           goto 17000
173      continue
           rstk(ptstk)=tan(rstk(ptstk))
           is=1
           goto 17000
174      continue
           rstk(ptstk)=atan(rstk(ptstk))
           is=1
           goto 17000
175      continue
           if(rstk(ptstk-1).eq.0..and.rstk(ptstk).eq.0.)then
             rstk(ptstk-1)=0.
           else
             rstk(ptstk-1)=atan2(rstk(ptstk-1),rstk(ptstk))
           endif
           is=2
           goto 17000
176      continue
           rstk(ptstk)=min(89.d0,max(-89.d0,rstk(ptstk)))
           rstk(ptstk)=exp(rstk(ptstk))
           is=1
           goto 17000
177      continue
           if(rstk(ptstk).lt.0.)then
             call scrtch('ATTENTION DANS LOG PARAM<0')
           endif
           rstk(ptstk)=log(abs(rstk(ptstk)))
           is=1
           goto 17000
178      continue
           if(rstk(ptstk).lt.0.)then
             call scrtch('ATTENTION DANS LOG10 PARAM<0')
           endif
           rstk(ptstk)=log10(abs(rstk(ptstk)))
           is=1
           goto 17000
179      continue
           if(rstk(ptstk).lt.0.)then
             call scrtch('ATTENTION DANS SQRT PARAM<0')
           endif
           rstk(ptstk)=sqrt(abs(rstk(ptstk)))
           is=1
           goto 17000
1700      continue
           rstk(ptstk-1)=mod(rstk(ptstk-1),rstk(ptstk))
           is=2
           goto 17000
1701      continue
           rstk(ptstk)=abs(rstk(ptstk))
           is=1
           goto 17000
1702      continue
           if(rstk(ptstk).ne.0.)then
             rstk(ptstk)=sign(1.d0,rstk(ptstk))
           endif
           is=1
           goto 17000
1703      continue
           rstk(ptstk)=dint(rstk(ptstk))
           is=1
           goto 17000
1704      continue
           rstk(ptstk)=dnint(rstk(ptstk))
           is=1
           goto 17000
1705      continue
          do 17050 ii=ptstk,ptstk-cparam(ptoper)+2,-1
            rstk(ptstk-cparam(ptoper)+1)=
     +         min(rstk(ptstk-cparam(ptoper)+1),rstk(ii))
17050      continue
           is=cparam(ptoper)
           goto 17000
1706      continue
          do 17060 ii=ptstk,ptstk-cparam(ptoper)+2,-1
            rstk(ptstk-cparam(ptoper)+1)=
     +         max(rstk(ptstk-cparam(ptoper)+1),rstk(ii))
17060      continue
           is=cparam(ptoper)
           goto 17000
c
17000    continue
         ptstk=ptstk-is+1
         goto 1000
 
18     continue
c         print*,'addparam',cparam(ptoper)+1
         cparam(ptoper)=cparam(ptoper)+1
         return
 
19     continue
c         print*,'idfonction on empile',vlmenu
         ptoper=ptoper+1
         oper(ptoper)=vlmenu
         cparam(ptoper)=0
         return
 
20    continue
c     rayon
      if(bd(0,adr).gt.point)then
c       carcle
        numer=bd(0,adr)
      else
c       arc
        numer=sqrt((bd(3,adr)-bd(1,adr))**2+(bd(4,adr)-bd(2,adr))**2)
      endif
      call afcalc
      return
 
21    continue
c     longueur
      if(bd(0,adr).eq.segmen)then
        numer=sqrt((bd(3,adr)-bd(1,adr))**2+(bd(4,adr)-bd(2,adr))**2)
      elseif(bd(0,adr).eq.arc)then
c       arc
        numer=sqrt((bd(3,adr)-bd(1,adr))**2+(bd(4,adr)-bd(2,adr))**2)
     +       *bd(5,adr)
      else
c       spline
        numer=longsp(adr)
      endif
      call afcalc
      return
 
22    continue
c     angle d'un arc en radiants
      numer=bd(5,adr)
      call afcalc
      return
 
23    continue
c     distance:dtp1xx
      if(savadr.eq.nul)then
        res(0)=point
        res(1)=savx
        res(2)=savy
        if(adr.eq.nul)then
          p2(0)=point
          p2(1)=x
          p2(2)=y
          numer=dtp1xx(res(0),p2)
        else
          numer=dtp1xx(res(0),bd(0,adr))
        endif
      else
        numer=dtp1xx(bd(0,savadr),bd(0,adr))
      endif
      call afcalc
      return
 
24    continue
c     distance:dtc1c2
      numer=dtc1c2(bd(0,savadr),bd(0,adr))
      call afcalc
      return
 
25    continue
c     push_adr
      savadr=adr
      savx=x
      savy=y
      return
 
26    continue
c     angle_droite (le plus petit angle positif)(en radiants)
      if(bd(0,savadr).eq.segmen)then
        p1(0)=point
        p1(1)=bd(1,savadr)
        p1(2)=bd(2,savadr)
        p2(0)=point
        p2(1)=bd(3,savadr)
        p2(2)=bd(4,savadr)
        call drp1p2(d1,p1,p2)
      else
        d1(0)=droite
        d1(1)=bd(1,savadr)
        d1(2)=bd(2,savadr)
        d1(3)=bd(3,savadr)
      endif
      if(bd(0,adr).eq.segmen)then
        p1(0)=point
        p1(1)=bd(1,adr)
        p1(2)=bd(2,adr)
        p2(0)=point
        p2(1)=bd(3,adr)
        p2(2)=bd(4,adr)
        call drp1p2(d2,p1,p2)
      else
        d2(0)=droite
        d2(1)=bd(1,adr)
        d2(2)=bd(2,adr)
        d2(3)=bd(3,adr)
      endif
      numer=atang2(d1(2),d1(1))-atang2(d2(2),d2(1))
      if(numer.lt.0.)then
        numer=pi+numer
      endif
      if(numer.gt.pi/2.)then
        numer=pi-numer
      endif
      numer=numer
      call afcalc
      return
 
27    continue
c     push_coord
      savadr=nul
      savx=x
      savy=y
      return
 
28    continue
c     dtcoord: distance entre (point | coord) et coord
      if(savadr.eq.nul)then
        numer=sqrt((savx-x)**2+(savy-y)**2)
      else
        numer=sqrt((bd(1,savadr)-x)**2+(bd(2,savadr)-y)**2)
      endif
      call afcalc
      return
 
999   ptstk=ptstk-1
1000  if(abs(rstk(ptstk)).le.infini)then
        numer=rstk(ptstk)
      else
        call scrtch('Overflow dans la calculette, on prend 0')
        numer=0.
      endif
      call afcalc
      end
