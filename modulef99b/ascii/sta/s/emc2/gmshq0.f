      subroutine gmshq0(ptdomn,nssd,err,
     +     xc,yc,x1,x2,x3,x4,y1,y2,y3,y4,f1,f2,f3,f4,w1,w2)
      integer ptdomn,nssd,err
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external voirco,drawbd,ligne,cou1rf
      integer ligne,cou1rf
 
      integer i,comptc,ptt,pt1,ptcomp,n,n1
      integer compt1,compt2,compt3,compt4
      integer cmp1,cmp2,cmp3,cmp4
      integer mini,maxi,step
      real xx1,xx2,yy1,yy2,vvx,vvy
      real xc(mxnode),yc(mxnode)
c     pour tracer des quadrangles par interpolation
      integer nb1,nb2,nb3,nb4
      real x1(mxnode),y1(mxnode)
      real x2(mxnode),y2(mxnode)
      real x3(mxnode),y3(mxnode)
      real x4(mxnode),y4(mxnode)
      real f1(mxnode),f2(mxnode),f3(mxnode),f4(mxnode)
      integer w1(nbpmx),w2(nbpmx)

      if(err.ne.0) return
      if(ptdomn.eq.nil) return
 
c     teste si decoupe en quadrangles
      ptt=cdaaar(ptdomn)
      if(car(ptt).eq.triang) then
        return
      endif
      ptcomp=cadar(ptdomn)

c     nombre de points sur la composante
c     astuce, on fait debuter la ligne sur le premier cote
      call freel(link)
      link=ligne(cadr(ptt),ptcomp,cadr(ptt))
      call aligne(link)
      comptc = nbintlk(-link)


c     nombre de points sur le premier cote
      compt1 = nbintlk(ligne1(cadr(ptt),ptcomp,caddr(ptt)))
      if(compt1.eq.0)  then
        call scrtch('ERREUR VOUS N''AVEZ PAS DEFINI LE 1ER COTE!')
        err=200
        return
c        print*,'voirdo:erreur vous n''avez pas defini le 1er cote!'
      endif
      if(car(ptt).eq.bande) then
      compt2 = nbintlk(ligne1(cadddr(ptt),ptcomp,cadddr(cdr(ptt))))
       if(compt2.eq.0)  then
        call scrtch('ERREUR VOUS N''AVEZ PAS DEFINI LE 2ER COTE!')
        err=200
        return
c        print*,'voirdo:erreur vous n''avez pas defini le 1er cote!'
       endif
       compt4= compt2
       compt3= abs(comptc-(compt1+compt2+compt2))
      else
        compt2 = (comptc-2*(compt1))/2
        compt3 = compt1
        compt4 = compt2
      endif
c       print *,'gmshq0: comptc,compt1,compt2,compt3,compt4 =',
c     +          comptc,compt1,compt2,compt3,compt4
      if(comptc.ne.compt1+compt2+compt3+compt4)  then
        print *,'gmshq0: comptc,compt1,compt2,compt3,compt4 =',
     +          comptc,compt1,compt2,compt3,compt4
       call scrtch('ERREUR nb de point contour!')
        err=300
      endif
c      print*,'voirdo:nombre de points sur le 1er cote:',compt
       
      cmp1 = compt1+1
      cmp2= cmp1 + compt2
      cmp3= cmp2 + compt3
      cmp4= cmp3 + compt4

      nb1 = 0
      nb2 = 0
      nb3 = compt3 +2
      nb4 = compt4 +2
c      print*,'voirdo:nombre de points sur le 2ieme cote:',comptx
      n=0
      pt1=link

12    continue
      if(pt1.ne.nil) then
        xx1=0.
        yy1=0.
        n1=0
        call extrm2(car(pt1),vvx,vvy,xx2,yy2)
        call gnin(bd(0,car(pt1)),xc(2),yc(2),nbnode(car(pt1))
     +                                      ,raison(car(pt1)))
c       doit on l'inverser?
        if(compos(droit,car(pt1)).eq.cadar(ptdomn)) then
          xc(nbnode(car(pt1)))=xx2
          yc(nbnode(car(pt1)))=yy2
          maxi=2
          mini=nbnode(car(pt1))
          step=-1
        else
          xc(1)=vvx
          yc(1)=vvy
          mini=1
          maxi=nbnode(car(pt1))-1
          step=1
        endif
        do 13 i=mini,maxi,step
          n=n+1
          n1=n1+1
          xx1=xx1+xc(i)
          yy1=yy1+yc(i)
          if(n.lt.cmp1) then
c           premier cote [ [
            nb1=nb1+1
            x1(nb1)=xc(i)
            y1(nb1)=yc(i)
          elseif(n.lt.cmp2) then
c           deuxieme cote [ [
            nb2=nb2+1
            x2(nb2)=xc(i)
            y2(nb2)=yc(i)
          elseif(n.lt.cmp3)  then
c           troisieme cote ]  ]
            nb3=nb3-1
            x3(nb3)=xc(i)
            y3(nb3)=yc(i)
          elseif(n.lt.cmp4)  then
c           quatrieme cote ]  ]
              nb4=nb4-1
              x4(nb4)=xc(i)
              y4(nb4)=yc(i)
          endif
13      continue
        pt1=cdr(pt1)
        goto 12
      endif
c      print*,'gmshq0:nb1=',nb1,' nb2=',nb2,' nb3=',nb3,' nb4=',nb4
c      print*, cmp1,cmp2,cmp3,cmp4,n
      nb1=compt1+1
      nb2=compt2+1
      nb3=compt3+1
      nb4=compt4+1
c--  update de extremites ------

      x1(nb1)= x2(1)
      y1(nb1)= y2(1)

      x2(nb2)= x3(nb3)
      y2(nb2)= y3(nb3)

      x3(1)  = x4(nb4) 
      y3(1)  = y4(nb4)
     
      x4(1)  = x1(1)
      y4(1)  = y1(1)

c      print*, 'cote1=',nb1,(x1(i),y1(i),i=1,nb1)   
c      print*, 'cote2=',nb2,(x2(i),y2(i),i=1,nb2)   
c      print*, 'cote3=',nb3,(x3(i),y3(i),i=1,nb3)   
c      print*, 'cote4=',nb4,(x4(i),y4(i),i=1,nb4)   
c     trace des quadrangles methode modulef
      if(nb1.eq.nb3.and.nb2.eq.nb4)  then
      call  gmshqq(nb1,nb2,nb3,nb4,x1,y1,x2,y2,x3,y3,x4,y4,nssd,
     +             car(cddddr(ptt)),
     +             car(ptt),
     +             err,f1,f2,f3,f4,w1,w2)
      elseif(nb2.eq.nb4)  then
      call  genban(nb1,nb2,nb3,nb4,x1,y1,x2,y2,x3,y3,x4,y4,nssd,
     +             car(cddddr(ptt)),
     +             car(ptt),
     +             err,f1,f2,f3,f4,w1,w2)
      else
        print *,' erreur ', nb1,nb2,nb3,nb4
        call scrtch(' Nb de point invalide ')
        err=500
        return
      endif
  

      end
