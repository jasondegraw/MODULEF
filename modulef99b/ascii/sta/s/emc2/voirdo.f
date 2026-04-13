      subroutine voirdo(ptdomn)
      integer ptdomn
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external voirco,drawbd,ligne,cou1rf
      integer ligne,cou1rf
 
      integer i,pt,is,compt,comptc,comptx,ptt,pt1,ptcomp,n,n1
      integer mini,maxi,step
      real vx,vy,xx1,xx2,yy1,yy2,vvx,vvy,dd
      real xc(mxnode),yc(mxnode)
c     pour tracer des quadrangles par interpolation
      integer nb1,nb2,nb3,nb4
      real x1(mxnode),y1(mxnode)
      real x2(mxnode),y2(mxnode)
      real x3(mxnode),y3(mxnode)
      real x4(mxnode),y4(mxnode)
      character buf*3
 
      if(ptdomn.eq.nil)then
        call scrtch('Cet element n''appartient a aucun domaine')
        return
      endif
c     affichage du numero  de ref du sous domaine
      write(buf,'(I3)')caaaar(ptdomn)
      i=caar(cadar(ptdomn))
      is=cdar(cadar(ptdomn))
c      print*,'sens du premier element de la composante exterieur',is
      call extrm2(i,xx1,yy1,xx2,yy2)
      vx=(xx2-xx1)*0.5
      vy=(yy2-yy1)*0.5
      if(is.eq.gauche)then
        vvx=-vy
        vvy= vx
      else
        vvx= vy
        vvy=-vx
      endif
      dd=sqrt(vvx**2+vvy**2)
      if(dd.eq.0.)dd=1.
      vvx=(xx1+xx2)*0.5+1.1*(vvx/dd)/echel
      vvy=(yy1+yy2)*0.5+1.1*(vvy/dd)/echel
c     la couleur est dependante du numero de sous domaine
      call ligh3(-1,-1,cou1rf(caaaar(ptdomn)))
      call thick(epais)
      call drw3tx(0.6,0.,0)
      call txt2d(buf,3,vvx,vvy)
c     affichage des composantes du sous domaine
      i=mapc(voirco,cdar(ptdomn))
      call draw3(0)
      call thick(epais)
c     elements interieurs
      pt=cdaar(ptdomn)
1     continue
      if(pt.ne.nil)then
        call drawad(car(pt),1)
        pt=cdr(pt)
        goto 1
      endif
      call thick(mince)
 
 
c     teste si decoupe en quadrangles
      ptt=cdaaar(ptdomn)
      if(car(ptt).eq.triang)then
        return
      endif
      if(car(ptt).eq.bande)then
        return
      endif
      call freel(link)
      ptcomp=cadar(ptdomn)
c     nombre de points sur le premier cote
      if(cadr(ptt).eq.nil.or.caddr(ptt).eq.nil)then
        call scrtch('ERREUR VOUS N''AVEZ PAS DEFINI LE 1ER COTE!')
c        print*,'voirdo:erreur vous n''avez pas defini le 1er cote!'
        return
      elseif(cadr(ptt).eq.caddr(ptt))then
c       un seul element
        link=cons(cadr(ptt),nil)
      else
        link=ligne(cadr(ptt),ptcomp,caddr(ptt))
        call aligne(link)
      endif
      compt=1
      pt1=link
10    continue
      if(pt1.ne.nil)then
        compt=compt+nbnode(car(pt1))-1
        pt1=cdr(pt1)
        goto 10
      endif
c      print*,'voirdo:nombre de points sur le 1er cote:',compt
 
c     nombre de points sur la composante
      call freel(link)
c     astuce, on fait debuter la ligne sur le premier cote
      link=ligne(cadr(ptt),ptcomp,cadr(ptt))
      call aligne(link)
      comptc=0
      pt1=link
11    continue
      if(pt1.ne.nil)then
        comptc=comptc+nbnode(car(pt1))-1
        pt1=cdr(pt1)
        goto 11
      endif
c      print*,'voirdo:nombre de points sur la composante:',comptc
 
      comptx=(comptc-2*(compt-1))/2+1
c      print*,'voirdo:nombre de points sur le 2ieme cote:',comptx
      n=0
      pt1=link
      xx1=0.
      yy1=0.
      n1=0
      x4(1)=1000.
12    continue
      if(pt1.ne.nil)then
        call extrm2(car(pt1),vvx,vvy,xx2,yy2)
        call gnin(bd(0,car(pt1)),xc(2),yc(2),nbnode(car(pt1))
     +                                      ,raison(car(pt1)))
c       doit on l'inverser?
        if(compos(droit,car(pt1)).eq.cadar(ptdomn))then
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
          if(n.eq.1)then
            call thick(epais)
            call drw3tx(0.6,0.,46)
            call txt2d('X',1,xc(i),yc(i))
            nb1=1
            x1(nb1)=xc(i)
            y1(nb1)=yc(i)
          elseif(n.le.compt)then
c           premier cote
            buf='I  '
            nb1=nb1+1
            x1(nb1)=xc(i)
            y1(nb1)=yc(i)
            if(n.eq.compt)then
              nb2=1
              x2(nb2)=xc(i)
              y2(nb2)=yc(i)
            endif
          elseif(n.le.compt+comptx-1)then
c           deuxieme cote
            buf='II '
            nb2=nb2+1
            x2(nb2)=xc(i)
            y2(nb2)=yc(i)
            if(n.eq.compt+comptx-1)then
              nb3=1
              x3(nb1-nb3+1)=xc(i)
              y3(nb1-nb3+1)=yc(i)
            endif
          elseif(n.le.2*compt+comptx-2)then
c           troisieme cote
            buf='III'
            nb3=nb3+1
            x3(nb1-nb3+1)=xc(i)
            y3(nb1-nb3+1)=yc(i)
            nb4=1
            if(n.eq.2*compt+comptx-2)then
              x4(1)=x1(1)
              y4(1)=y1(1)
            endif
          else
c           quatrieme cote
            buf='IV '
            if(nb4.ne.nb2)then
              nb4=nb4+1
              x4(nb2-nb4+1)=xc(i)
              y4(nb2-nb4+1)=yc(i)
            endif
          endif
          if(    n.eq.compt
     +       .or.n.eq.compt+comptx-1
     +       .or.n.eq.2*compt+comptx-2
     +       .or.n.eq.comptc)then
c           on est sur une transition de cote
            call thick(epais)
            if(n.ne.comptc)then
              call drw3tx(0.6,0.,46)
              call txt2d('X',1,xc(i),yc(i))
            endif
            call drw3tx(0.6,0.,0)
            call txt2d(buf , 3 , xx1/float(n1) , yy1/float(n1))
            xx1=0.
            yy1=0.
            n1=0
          endif
13      continue
        pt1=cdr(pt1)
        goto 12
      endif
c      print*,'voirdo:nb1=',nb1,' nb2=',nb2,' nb3=',nb3,' nb4=',nb4
      nb4=nb4+1
      x4(nb4)=x3(1)
      y4(nb4)=y3(1)
c     trace des quadrangles methode modulef
      call drawq(nb1,nb2,nb3,nb4,x1,y1,x2,y2,x3,y3,x4,y4)
c     trace des quadrangles methode marrocco
c      call drawqq(nb1,nb2,nb3,nb4,x1,y1,x2,y2,x3,y3,x4,y4)
      end
