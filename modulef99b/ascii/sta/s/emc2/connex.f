      subroutine connex
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
c     fabrique toutes les composantes connexes
c
      external nxadja
      integer  nxadja
 
c     dans les composantes le cdr(car(ptcomp)) indique sur quelle compos
c     on est ( la droite ou la gauche).
 
      integer  i,j,k,idebut,jdebut,nuextr
c     pour avoir l'extremitee suivante
      integer nextrx(2)
      data nextrx/droit,gauche/
 
      do 1 i=1,ptbd
        if(   bd(0,i).eq.arc
     +    .or.bd(0,i).eq.segmen
     +    .or.bd(0,i).eq.spline)
     +  then
          do 2 j=gauche,droit
            conx(j,i)=nxadja(i,nextrx(j),nuextr)
            cnx(j,i)=nuextr
            compos(j,i)=nul
2         continue
        endif
1     continue
 
      comp=nil
      idebut=1
999   continue
c      print*,'recherche d''une ligne n''ayant pas ses deux chainages'
c     +      ,' de composantes connexes crees'
      do 3 i=idebut,ptbd
        if(   bd(0,i).eq.arc
     +    .or.bd(0,i).eq.segmen
     +    .or.bd(0,i).eq.spline)
     +  then
          if(compos(gauche,i).eq.nul)then
            j=gauche
c            print*,'connex:l''element',i,' a sa composante gauche'
c     +            ,' non calculee'
            goto 4
          elseif(compos(droit,i).eq.nul)then
            j=droit
c            print*,'connex:l''element',i,' a sa composante droite'
c     +            ,' non calculee'
            goto 4
          endif
        endif
3     continue
c     tout les chainages des composantes connexes sont pleins
      return
 
4     continue
c     creation de la composante
      comp=cons(cons(i,j),comp)
 
c      print*,'connex:numero de composante',compos(j,i)
 
      idebut=i
      jdebut=j
 
5     continue
c     le suivant de i est le precedant dans la liste des adjacents
c     de i en son extremitee 1 ou 2 selon la composante de i que l'on
c     parcourt
c     verification que la composante cnx(j,i) de conx(j,i) est libre
c     creation du pointeur inverse vers la composante
      if(compos(j,i).ne.nul) then
        call scrtch('CONNEX: ERREUR COMPOSANTE DEJA OCCUPEE')
        print*,'CONNEX:',conx(j,i),' SUIVANT DE',i,' A SA COMPOSANTE'
     +        ,compos(j,i),' DE DEJA OCCUPEE'
        print*,' CONX(1:2,I),CNX(1:2,I)='
     +         ,conx(1,i),conx(2,i),cnx(1,i),cnx(2,i)
        call thick(epais)
        call draw(bd(0,i))
        call draw(bd(0,conx(j,i)))
        call thick(mince)
        pause
        goto 999
      endif
c     creation du pointeur inverse vers la composante
      compos(j,i)=comp
      k=i
      i=conx(j,k)
      j=cnx (j,k)
      if(i.ne.idebut.or.j.ne.jdebut)then
c       element suivant de la composante
        goto 5
      else
c       une autre composante
        goto 999
      endif
      end
