      subroutine gene12(label,refpts,nupt,tag,ntaco,nucour)
      integer label
c
c     genere donnes sur l'etiquette label pour apnopo a partir de la bd
c
      include 'emc2_commons.ins'
      include 'ext_flisp.ins'
c
      external verifc,ligne
      real verifc
      integer ligne

      save
 
      character*80 titre,fichie
      character*60 nnnopo
      character*100 forma
      character*4 chnud
      integer nfonc
      integer nulign,nbarc,nbarc0,nbarc1,nbseg,nextr1,nextr2,nbpts
     +              ,nbspli
      integer i,j,k,refpts(gauche:droit,mxbd),nupt(gauche:droit,mxbd)
     +             ,tag(mxbd),depl,impres,err
      integer nud,niv,nsil,ncomp,nbrint,iopt,nbreli,ntaco(mxbd/8),nffron
      integer ptdomn,ptcomp,pt,pt1,pt2,tete,ptt,fin
      real surfac
      integer nbdomn,nulast
      logical nusd(3),inv
c     pour les arcs, donne le numero de la courbe
      integer nucour(mxbd)
c     maxi des nuref des arcs
      integer mxnrfa
      integer nur
      integer nuextr
c     mesure la longueur desiree des cotes des triangles
c      ayant pour sommet ce point
      real hloc
c     coef sur le h_local
      real coefhl
      integer nquad,imax
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
       integer intg,type,contrs,mini,maxi
       real minr,maxr
       logical bool
cccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
       real    xc(maxgen),yc(maxgen)
 
 
      do 1111 i=1,mxbd
        refpts(gauche,i)=0
        refpts(droit ,i)=0
        nupt(gauche,i)  =0
        nupt(droit,i)   =0
1111  continue
 
c     nombre d'arcs
      nbarc=0
c     nombre d'arc de ref #0
      nbarc1=0
c     nombre d'arc de ref =0
      nbarc0=0
c     nombre de segments
      nbseg=0
c     maxi des nuref des arcs
      mxnrfa=0
c     nombre de spline
      nbspli=0
c     h local par defaut
      hloc=1.
c     coef sur h local par defaut
      coefhl=1.
 
9001  continue
      call intext('Donnez le prefix des noms de fichiers de generation:'#FR
C     call intext('give the prefix part of file''s name for generation:'#GB
     +         ,80,fichie,i)
      if(i.eq.0) then
        call scrtch('nom de fichier vide, on abandonne !')              #FR
C       call scrtch('file name empty => cancel !')                      #GB
       return
      endif
      if(fouvri(label,fichie(1:i)//exdata,' ',0).ne.0) then
        call scrtch('PB dans open de votre fichier, changer de nom.')
        goto 9001
      endif
 
9002  continue
      titre=fichie(1:i)
      nnnopo=fichie(1:i) // exnopo
 
      write(label,'(A80)',err=9999)titre
c     parametre d'impression
      impres=2
c-------------------------------------------------------------
c     generation des points intermediaires des arcs et des splines
c      des segments en sommet de bd. le tableau nupt d'un arc ou d'un
c      segment ou d'une spline
c      pointe sur le premier point intermediaire de cet objet
c      et ceci a gauche et a droit dans le cas d'une fissure
c-------------------------------------------------------------
      call bd2bdg(err)
      if(err.ne.0)then
        call scrtch('Impossible de convertir la bd?, ABANDON.')
        return
      endif
      call raztag(tag,mxbd)
      depl=1
c     parcourt de touts les domaines
      ptdomn=sdomn
35    continue
      if(ptdomn.ne.nil)then
c       parcourt des composantes du domaine
        pt1=cdr(car(ptdomn))
37      continue
        if(pt1.ne.nil)then
          ptcomp=car(pt1)
          if(ptcomp.ne.nil)then
c           parcourt des elements de la composante
            i=caar(ptcomp)
            nuextr=cdar(ptcomp)
38          continue
              pt=finbd+depl
              nbnode(i)=max(nbnode(i),2)
              if(raison(i).le.0.)then
                raison(i)=1.
              endif
              if(fissur(i))then
                fin=droit
c               teste si on des numero de ref a droite et a gauche
c               cela est necessair pour recol
                if(nuref(droit,i).eq.nuref(gauche,i))then
                  call scrtch('ATTENTION:fissure avec memes ref a'
     +               //' droite et a gauche: NE sera pas fissuree'
     +               //' apres RECOL')
                endif
              else
                fin=gauche
              endif
 
              do j=gauche,fin
 
              if(bd(0,i).eq.arc.and.tag(i).eq.0)then
c               generation des points intermediaires des arcs
                if(pt+nbnode(i).ge.mxbd)then
                   call scrtch('ERREUR pas de place libre, on ne peut'
     +                        //  ' generer les donnees pour APNOPO')
                   print*,'FINBD=',finbd,' MXBD=',mxbd
     +                   ,' NBNODE=',nbnode(i)
                   if(label.ne.6)then
                     close (label)
                   endif
                   call bd3bd2
                   return
                endif
                nbarc=nbarc+1
                mxnrfa=max(mxnrfa,nuref(gauche,i),nuref(droit,i))
                if(nuref(gauche,i).ne.0.or.nuref(droit,i).ne.0)then
                  nbarc1=nbarc1+1
                else
                  nbarc0=nbarc0+1
                endif
c               generation des points intermediaires
                call gnin(bd(0,i),xc,yc,nbnode(i),raison(i))
                nupt(j,i)=pt
                do 31 k=1,nbnode(i)-2
                  bd(0,pt)=point
                  bd(1,pt)=xc(k)
                  bd(2,pt)=yc(k)
                  nuref(gauche,pt)=nuref(j,i)
                  adjabd(pt)=nil
                  pt=pt+1
31              continue
                depl=depl+nbnode(i)-2
              elseif(bd(0,i).eq.spline.and.tag(i).eq.0)then
c                print*,'generation points intermediaires des splines'
                if(pt+nbnode(i).ge.mxbd)then
                   call scrtch('ERREUR pas de place libre, on ne peut'
     +                        //  ' generer les donnees pour APNOPO')
                   print*,'FINBD=',finbd,' MXBD=',mxbd
     +                   ,' NBNODE=',nbnode(i)
                   if(label.ne.6)then
                     close (label)
                   endif
                   call bd3bd2
                   return
                endif
                nbspli=nbspli+1
                call gnin(bd(0,i),xc,yc,nbnode(i),raison(i))
c            print*,'gener2:on genere',nbnode(i)-2,' points a partir de'
c     +            ,pt
                nupt(j,i)=pt
                do 3 k=1,nbnode(i)-2
                  bd(0,pt)=point
                  bd(1,pt)=xc(k)
                  bd(2,pt)=yc(k)
                  nuref(gauche,pt)=nuref(j,i)
                  adjabd(pt)=nil
                  pt=pt+1
3               continue
                depl=depl+nbnode(i)-2
              elseif(bd(0,i).eq.segmen.and.tag(i).eq.0)then
                nbseg=nbseg+1
              elseif(bd(0,i).ne.arc.and.bd(0,i).ne.segmen
     +                             .and.bd(0,i).ne.spline)then
                call scrtch('GENERE:ERREUR DE TYPE D''ELEMENT'
     +                  //  ' DE COMPOSANTE')
                print*,bd(0,i)
              endif
 
              enddo
              tag(i)=1
c             element suivant
              pt2=conx(nuextr,i)
              nuextr=cnx(nuextr,i)
              i=pt2
              if(i.ne.caar(ptcomp).or.nuextr.ne.cdar(ptcomp))then
                goto 38
              endif
          endif
c         composante suivante
          pt1=cdr(pt1)
          goto 37
        endif
c       parcourt des elements interieurs au domaine
        nbrint=0
        pt1=cdr(car(car(ptdomn)))
36      continue
        if(pt1.ne.nil)then
          pt=finbd+depl
          i=car(pt1)
c          print*,'il y a des elements interieurs'
c         generation des points intermediaires
          if(pt+nbnode(i).gt.mxbd)then
             call scrtch('ERREUR pas de place libre, on ne peut'
     +                  //  ' generer les donnees pour APNOPO')
             if(label.ne.6)then
               close (label)
             endif
             call bd3bd2
             return
          endif
          if(nbnode(i).gt.0)call gnin(bd(0,i),xc,yc,nbnode(i),raison(i))
          if(bd(0,i).eq.point.and.tag(i).eq.0)then
c           generation d'un point interieur
            tag(i)=1
            bd(0,pt)=bd(0,i)
            bd(1,pt)=bd(1,i)
            bd(2,pt)=bd(2,i)
            nuref(gauche,pt)=nuref(gauche,i)
            adjabd(pt)=nil
            nupt(gauche,i)=pt
            depl=depl+1
            nbrint=nbrint+1
          elseif(bd(0,i).eq.segmen.and.tag(i).eq.0)then
c           generation des points intermediaires
            tag(i)=1
            nupt(gauche,i)=pt
            do 32 j=1,nbnode(i)-2
              bd(0,pt)=point
              bd(1,pt)=xc(j)
              bd(2,pt)=yc(j)
              nuref(gauche,pt)=nuref(gauche,i)
              adjabd(pt)=nil
              pt=pt+1
32          continue
            depl=depl+nbnode(i)-2
            nbrint=nbrint+nbnode(i)
          elseif(bd(0,i).eq.arc.and.tag(i).eq.0)then
c           generation des points intermediaires
            tag(i)=1
            nupt(gauche,i)=pt
            do 311 j=1,nbnode(i)-2
              bd(0,pt)=point
              bd(1,pt)=xc(j)
              bd(2,pt)=yc(j)
              nuref(gauche,pt)=nuref(gauche,i)
              adjabd(pt)=nil
              pt=pt+1
311         continue
            depl=depl+nbnode(i)-2
            nbrint=nbrint+nbnode(i)
          elseif(bd(0,i).eq.spline.and.tag(i).eq.0)then
c           generation des points intermediaires
            tag(i)=1
            nupt(gauche,i)=pt
            do 312 j=1,nbnode(i)-2
              bd(0,pt)=point
              bd(1,pt)=xc(j)
              bd(2,pt)=yc(j)
              nuref(gauche,pt)=nuref(gauche,i)
              adjabd(pt)=nil
              pt=pt+1
312         continue
            depl=depl+nbnode(i)-2
            nbrint=nbrint+nbnode(i)
          else
            call scrtch('GENERE:ERREUR DE TYPE D''ELEMENT'
     +                  //  ' INTERIEUR')
            print*,'GENERE: ERREUR DE TYPE D''UN ELEMENT INTERIEUR'
     +            ,bd(0,i)
          endif
c         element interieur suivant
          pt1=cdr(pt1)
          goto 36
        endif
c        print*,'genere: nombre de points interieurs generes',nbrint,
c     +         ' pour le domaine',ptdomn
c       domaine suivant
        ptdomn=cdr(ptdomn)
        goto 35
      endif
      if(nbarc.eq.0.and.nbseg.eq.0.and.nbspli.eq.0)then
        call scrtch('Il n''y a rien a generer pour APNOPO')
        if(label.ne.6)then
          close (label)
        endif
        call bd3bd2
        return
      endif
      depl=depl-1
 
c      print*,'nombre d''arcs de nuref=0 :',nbarc0
c      print*,'nombre d''arcs de nuref#0 :',nbarc1
c      print*,'nuref maxi des arcs       :',mxnrfa
c      print*,'nombre d''arcs            :',nbarc
c      print*,'nombre de segments        :',nbseg
c      print*,'nombre de splines         :',nbspli
 
      if(nbarc1+nbarc0.ne.0)then
c       generation de courbes
        write(label,4099)impres,mxnrfa,nbarc1
4099    format(1x,'COUR',/,
     +  1x,i4,'  $ IMPRE    NFONC REFMAXI=',i4,' NBARC1=',i4,' $')
      endif
      nfonc=0
c     re_parcourt 1 des domaines pour generer les courbes de ref #0
      call raztag(tag,mxbd)
      ptdomn=sdomn
4000  continue
      if(ptdomn.ne.nil)then
c       parcourt des composantes du domaine
        pt1=cdr(car(ptdomn))
4001    continue
        if(pt1.ne.nil)then
          ptcomp=car(pt1)
          if(ptcomp.ne.nil)then
c           parcourt des elements de la composante
            i=caar(ptcomp)
            nuextr=cdr(car(ptcomp))
4002        continue
              if(bd(0,i).eq.arc.and.nuref(gauche,i).ne.0
     +          .and.tag(i).eq.0)then
                tag(i)=1
                nfonc=nfonc+1
                nucour(i)=nfonc
c                print*,'ecriture de la courbe de ref #0 numero:',nfonc
                call fcourb(forma,nfonc)
                write(label,forma)nfonc,-bd(1,i),-bd(2,i)
     +           ,-((bd(1,i)-bd(3,i))**2+(bd(2,i)-bd(4,i))**2)
     +           ,nuref(gauche,i)
              endif
c             element suivant
              pt2=conx(nuextr,i)
              nuextr=cnx(nuextr,i)
              i=pt2
              if(i.ne.caar(ptcomp).or.nuextr.ne.cdar(ptcomp))then
                goto 4002
              endif
          endif
c         composante suivante
          pt1=cdr(pt1)
          goto 4001
        endif
c       domaine suivant
        ptdomn=cdr(ptdomn)
        goto 4000
      endif
 
c      re_parcourt 2 des domaines pour generer les courbes de ref =0
      ptdomn=sdomn
5000  continue
      if(ptdomn.ne.nil)then
c       parcourt des composantes du domaine
        pt1=cdr(car(ptdomn))
5001    continue
        if(pt1.ne.nil)then
          ptcomp=car(pt1)
          if(ptcomp.ne.nil)then
c           parcourt des elements de la composante
            i=caar(ptcomp)
            nuextr=cdar(ptcomp)
5002        continue
              if(bd(0,i).eq.arc.and.nuref(gauche,i).eq.0
     +        .and.tag(i).eq.0)then
                tag(i)=1
                nfonc=nfonc+1
                nucour(i)=nfonc
c            print*,'ecriture de la courbe de ref 0 numero:'
c     +            ,nfonc
                call fcourb(forma,nfonc)
                write(label,forma)nfonc,-bd(1,i),-bd(2,i)
     +           ,-((bd(1,i)-bd(3,i))**2+(bd(2,i)-bd(4,i))**2)
     +           ,nuref(gauche,i)
              endif
c             element suivant
              pt2=conx(nuextr,i)
              nuextr=cnx(nuextr,i)
              i=pt2
              if(i.ne.caar(ptcomp).or.nuextr.ne.cdar(ptcomp))then
                goto 5002
              endif
          endif
c         composante suivante
          pt1=cdr(pt1)
          goto 5001
        endif
c       domaine suivant
        ptdomn=cdr(ptdomn)
        goto 5000
      endif
      if(nbarc1+nbarc0.ne.0)then
c       genere le fin des courbes
        write(label,8001)
8001    format(1x,'FIN')
       endif
 
c     on va mettre dans refpts le numero du point dans l'ensemble des po
      nbpts=0
      do 43 i=ptbd+1,finbd+depl
        if(bd(0,i).eq.point)then
          nbpts=nbpts+1
          refpts(gauche,i)=nbpts
          refpts(droit ,i)=nbpts
        endif
43    continue
 
c     generation des points caracteristiques
      write(label,904)impres,nbpts
904   format(1x,'POIN',/,
     +       1x,i4,1x,i4,'      $ IMPRE  NPOINT $',/,
     +       1x,'$ NOP NOREF(NOP)      X(NOP).       Y(NOP).  $')
      do 9 i=ptbd+1,finbd+depl
         if(bd(0,i).eq.point)then
           nur=nuref(gauche,i)
c          adjacents en ce point
           pt1=adjabd(i)
           if(pt1.ne.nil)then
             k=nil
9010         continue
             if(pt1.ne.nil)then
               j=car(car(pt1))
c               print*,'gener2:l''element adjacent au point',i,' est',j
               if(nuref(gauche,i).eq.nuref(gauche,j))then
c                on memorise l'element qui a la meme ref
                 k=j
               endif
               pt1=cdr(pt1)
               goto 9010
             endif
             if(k.ne.nil)then
c              il y a un element de meme ref
               if(bd(0,k).eq.arc)then
                 nur=nucour(k)
               elseif(bd(0,k).eq.segmen)then
                 if(nuref(gauche,k).eq.0)then
                   nur=nuref(gauche,k)
                 else
                   nur=nuref(gauche,k)+nbarc0+nbarc1
                 endif
               elseif(bd(0,k).eq.spline)then
                 nur=nuref(gauche,k)
               else
                 call scrtch('GENER2:ELEMENT ADJACENT DE MAUVAIS TYPE')
                 print*,'GENER2:ELEMENT ADJACENT DE MAUVAIS TYPE'
               endif
             else
c              il n'y a pas d'element de meme ref que ce point
               if(nuref(gauche,i).eq.0)then
                 nur=0
               else
                 nur=nuref(gauche,i)+nbarc0+nbarc1
               endif
             endif
           endif
           write(label,905)refpts(gauche,i),nur,bd(1,i),bd(2,i)
     +                    ,nuref(gauche,i)
905        format(1x,i4,6x,i4,6x,g13.6,2x,g13.6,' $ NUREF=',i4,' $')
         endif
9     continue
 
c     generation des lignes caracteristiques
c      on en profite pour mettre dans refpts des arc et segments et spli
c      le numero de ligne
      write(label,906)impres,nbarc+nbseg+nbspli
906   format(1x,'LIGN',/,
     +     1x,i4,1x,i4,'     $ IMPRE   NDLM   $',/,
     +     1x,'$NOLIGN  NOELIGN NEXTR1  NEXTR2  NOREFL  NFFRON'
     +       ,'      RAISON     $')
      nulign=0
c     re_parcourt de touts les elements de toutes les composantes
c                 de tous les domaines
c     parcourt de tout les domaines
      call raztag(tag,mxbd)
      ptdomn=sdomn
350   continue
      if(ptdomn.ne.nil)then
c       parcourt des composantes du domaine
        pt1=cdr(car(ptdomn))
370     continue
        if(pt1.ne.nil)then
          ptcomp=car(pt1)
          if(ptcomp.ne.nil)then
c           parcourt des elements de la composante
            i=caar(ptcomp)
            nuextr=cdar(ptcomp)
380         continue
              if(fissur(i))then
                fin=droit
              else
                fin=gauche
              endif
              do k=gauche,fin
              if(bd(0,i).eq.arc.and.tag(i).eq.0)then
c                           ===
                nulign=nulign+1
                refpts(k,i)=nulign
                nextr1=refpts(k,nuref1(k,i))
                nextr2=refpts(k,nuref2(k,i))
c                 nextr1=refpts(k,adp1(i))
c                 nextr2=refpts(k,adp2(i))
                if(nbnode(i).gt.2)then
                  nffron=-1
                else
                  nffron=0
                endif
                nur=nucour(i)
                write(label,907)nulign,nbnode(i),nextr1,nextr2,nur
     +                         ,nffron,raison(i),nuref(k,i)
907             format(3x,i4,5x,i4,5x,i4,5x,i4,5x,i4,5x,i4,5x,
     +                 g13.6,' $ NUREF=',i4,' $')
c               boucle pour decrire les points intermediaires sur l'arc
                do 8 j=1,nbnode(i)-2
                  write(label,909)refpts(k,nupt(k,i)+j-1)
909               format(1x,i4,'         $ NOEL       ARC $')
8               continue
              elseif(bd(0,i).eq.spline.and.tag(i).eq.0)then
c                               ======
                nulign=nulign+1
                refpts(k,i)=nulign
                nextr1=refpts(k,nuref1(k,i))
                nextr2=refpts(k,nuref2(k,i))
c                 nextr1=refpts(k,adp1(i))
c                 nextr2=refpts(k,adp2(i))
                if(nbnode(i).gt.2)then
                  nffron=-1
                else
                  nffron=0
                endif
                nur=nuref(k,i)
                write(label,911)nulign,nbnode(i),nextr1,nextr2,nur
     +                         ,nffron,raison(i),nuref(k,i)
911             format(3x,i4,5x,i4,5x,i4,5x,i4,5x,i4,5x,i4,5x,
     +                 g13.6,' $ NUREF=',i4,' $')
c               boucle pour decrire les points intermediaires sur la spl
                do 10 j=1,nbnode(i)-2
                  write(label,910)refpts(k,nupt(k,i)+j-1)
910               format(1x,i4,'         $ NOEL       SPLINE  $')
10               continue
              elseif(bd(0,i).eq.segmen.and.tag(i).eq.0)then
c                               =======
                nulign=nulign+1
                refpts(k,i)=nulign
                nextr1=refpts(k,nuref1(k,i))
                nextr2=refpts(k,nuref2(k,i))
c                 nextr1=refpts(k,adp1(i))
c                 nextr2=refpts(k,adp2(i))
                if(nuref(k,i).eq.0)then
                  nur=nuref(k,i)
                else
                  nur=nuref(k,i)+nbarc0+nbarc1
                endif
                write(label,908)nulign,nbnode(i),nextr1,nextr2,nur
     +                         ,raison(i),nuref(k,i)
908             format(3x,i4,5x,i4,5x,i4,5x,i4,5x,i4,5x,' 0',5x
     +                 ,g13.6,' $ NUREF=',i4,' $')
              endif
              enddo
              tag(i)=1
c             element suivant
              pt2=conx(nuextr,i)
              nuextr=cnx(nuextr,i)
              i=pt2
              if(i.ne.caar(ptcomp).or.nuextr.ne.cdar(ptcomp))then
                goto 380
              endif
          endif
c         composante suivante
          pt1=cdr(pt1)
          goto 370
        endif
c       domaine suivant
        ptdomn=cdr(ptdomn)
        goto 350
      endif
 
c-----------------------------------------------------------
c     generation de la demande de triangulation du sous_domaine
c-----------------------------------------------------------
c     nombre de sous domaine traites
      nbdomn=0
c     tableau des 3 sous domaines utilises comme registres
      nusd(1)=.false.
      nusd(2)=.false.
      nusd(3)=.false.
c     index dans nusd du dernier sous domaine utilise
      nulast=nil
c     creation des points internes
      ptdomn=sdomn
c     parcourt des sous domaines (ptdomn)
1001  continue
      if(ptdomn.ne.nil)then
        nud=car(car(car(car(ptdomn))))
c       niveau de sd de ce sous domaine gere automatiquement
        do 808 i=1,3
          if(.not.nusd(i))then
            nusd(i)=.true.
            niv=i
            goto 811
          endif
808     continue
811     continue
c       nombre de composantes ncomp de ce sous domaine
        ncomp=0
c       nombre de lignes de ce sous domaine
        nbreli=0
c       tete de la liste des lignes de ce sous domaine
        tete=cons(nil,nil)
        pt1=cdr(car(ptdomn))
c       parcourt des composantes du sous domaine (pt1)
1002    continue
        if(pt1.ne.nil)then
          ncomp=ncomp+1
c         verification de la composante et chainage dans link des elemen
c                      de la composante
          ptcomp=car(pt1)
          surfac=verifc(ptcomp)
          link=ligne(caar(ptcomp),ptcomp,caar(ptcomp))
c         on met cette liste en queue de la liste tete
          cdr(last(tete))=link
          link=nil
c         nombre de lignes de cette composante dans ntaco(ncomp)
          ntaco(ncomp)=0
c         parcourt de la composante (ptcomp)
          i=caar(ptcomp)
          nuextr=cdar(ptcomp)
c          if(nuextr.eq.droit)then
c            print*,'gener2:composante droite'
c          else
c            print*,'gener2:composante gauche'
c          endif
          inv=.false.
1003      continue
          nbreli=nbreli+1
          ntaco(ncomp)=ntaco(ncomp)+1
          if(ntaco(ncomp).eq.1)then
c           premiere ligne d'une composante, doit on inverser cette lign
c            print*,'numero composante=',ncomp
c            if(nuextr.eq.droit)then
c              print*,'on est a droite de la ligne',i
c            else
c              print*,'on est a gauche de la ligne',i
c            endif
c           si c'est la 1ere composante, on supose que l'on a designe
c           l'interieur, donc si sur i la composante est droite, on inve
c           si c'est pas la 1ere composante, on supose que l'on a design
c           l'exterieur, donc si sur i la composante est droite, on inve
            if(     (nuextr.eq.droit .and.ncomp.eq.1)
     +         .or. (nuextr.eq.droit.and.ncomp.gt.1) )then
c              print*,'la 1ere ligne de la composante',ptcomp
c     +              ,' est inversee'
              inv=.true.
            endif
          endif
c         ligne suivante
          pt2=conx(nuextr,i)
          nuextr=cnx(nuextr,i)
          i=pt2
          if(i.ne.caar(ptcomp).or.nuextr.ne.cdar(ptcomp))then
            goto 1003
          endif
          if(inv)then
            ntaco(ncomp)=-ntaco(ncomp)
          endif
c         composante suivante
          pt1=cdr(pt1)
          goto 1002
        endif
c       nombre de points internes fixes
        nbrint=0
        pt1=cdaar(ptdomn)
1005    continue
        if(pt1.ne.nil)then
          i=car(pt1)
          if(bd(0,i).eq.point)then
            nbrint=nbrint+1
          elseif(bd(0,i).eq.arc
     +       .or.bd(0,i).eq.segmen
     +       .or.bd(0,i).eq.spline)then
            nbrint=nbrint+nbnode(i)
          endif
c         element interne suivant
          pt1=cdr(pt1)
          goto 1005
        endif
        if(nbrint.eq.0)then
          iopt=1
        else
          iopt=-1
        endif
c       on a terminer la premiere inspection de ce sous domaine
 
c       nsil sera bientot affecte a d"autres responsabilitees plus eleve
        nsil=1
 
 
        ptt=cdaaar(ptdomn)
        if(car(ptt).ne.triang)then
c         quadrangles
c         adresse en bd  du premier cote      : cadr(ptt)
c         adresse de la composante exterieure : cadar(ptdomn)
c         composante droite ou gauche?
          if(compos(droit,cadr(ptt)).eq.cadar(ptdomn))then
c            print*,'gener2:le 1er cote',cadr(ptt)
c     &            ,' appartient a la compo droite',cadar(ptdomn)
            nsil=-1
          elseif(compos(gauche,cadr(ptt)).eq.cadar(ptdomn))then
            nsil=1
c            print*,'gener2:le 1er cote',cadr(ptt)
c     &            ,' appartient a la compo gauche',cadar(ptdomn)
          else
            print*,'GENER2 ERREUR LE 1ER COTE APPARTIENT A RIEN'
            nsil=0
          endif
          write(label,850)impres,niv,nud,nbreli,nsil
850       format(1x,'QUAC',/
     +     5(1x,i4),'       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $')
 
c         calcule de tete pour les quadrangles (liste des lignes dans l'
c                                                des quadrangles)
          call freel(tete)
          tete=cons(nil,nil)
          cdr(tete)=ligne(cadr(ptt),cadar(ptdomn),cadr(ptt))
        else
c         triangles
          write(label,801)impres,niv,nud,nbreli,nsil
801       format(1x,'TRIH',/
     +     5(1x,i4),'       $   IMPRE  NIVEAU  NUDSD  NBRELI  NSIL  $')
        endif
 
c       parcourt de tete pour genener toutes les refs aux lignes
c        si triangles   tete = lignes dans l'ordre du domaine
c        si quadrangles tete = lignes dans l'ordre du quadrangle
        pt1=cdr(tete)
2000    continue
        if(pt1.ne.nil)then
          if(car(pt1).ge.0)then
            k=gauche
          else
            k=droit
          endif
          write(label,802)refpts(k,abs(car(pt1)))
802       format(1x,i4,'                 $    NOLI    $')
          pt1=cdr(pt1)
          goto 2000
        endif
 
        call aligne(cdr(tete))
        if(car(ptt).ne.triang)then
c         quadrangles
c         ===========
          call freel(link)
          ptcomp=cadar(ptdomn)
c         nombre de points sur le premier cote
          if(cadr(ptt).eq.caddr(ptt))then
c           un seul element
            link=cons(cadr(ptt),nil)
          else
            link=ligne(cadr(ptt),ptcomp,caddr(ptt))
            call aligne(link)
          endif
          imax=1
          pt1=link
915       continue
          if(pt1.ne.nil)then
            imax=imax+nbnode(car(pt1))-1
            pt1=cdr(pt1)
            goto 915
          endif
          if(car(ptt).eq.quadra)then
c           quadrangles
            nquad=1
          else
c           quadrangles decoupes en triangles
            if(cadddr(ptt).eq.oui)then
c             coins traites)
              if(car(cddddr(ptt)).eq.droit)then
c               triangles reguliers decoupes a droite
                nquad=-2
              elseif(car(cddddr(ptt)).eq.gauche)then
c               triangles reguliers decoupes a gauche
                nquad=-3
              else
c               triangles non reguliers
                nquad=-1
              endif
            else
c             coins pas traites
              if(car(cddddr(ptt)).eq.droit)then
c               triangles reguliers decoupes a droite
                nquad=-4
              elseif(car(cddddr(ptt)).eq.gauche)then
c               triangles reguliers decoupes a gauche
                nquad=-5
              else
c               triangles non reguliers
                nquad=0
              endif
            endif
          endif
          write(label,916)imax,nquad
916       format(1x,i4,1x,i4,'    $    IMAX    NQUAD $')
        else
c         triangles
c         =========
          write(label,803)ncomp,nbrint,iopt
803       format(3(1x,i4),'  $  NCOMP  NBRINT   IOPT  $')
 
c         nombre de lignes de chaque composante
          do 2001 i=1,ncomp
            write(label,804)ntaco(i)
804         format(1x,i5,'                 $    NTACO    $')
2001      continue
 
c         generation des ref et du h local aux points interieurs
          mini=0
          maxi=0
          minr=epsilo
          maxr=10.
          contrs=1
          type=1
          write(chnud,'(I4)')nud
          call innum('Donnez le coef a appliquer sur les H locaux'
     +      // ' calcules automatiquement (Sous domaine '
     +      // chnud // ' ): '
     +    ,coefhl,intg,bool,type,contrs,mini,maxi,minr,maxr)
c          print*,'coef sur h local=',coefhl
 
          pt1=cdr(car(car(ptdomn)))
2006      continue
          if(pt1.ne.nil)then
            i=car(pt1)
c           on rajoute cet element a la liste tete
            cdr(tete)=cons(i,cdr(tete))
            if(bd(0,i).eq.point)then
c                         ====
c             calcul du h local (temporairement on le demande a la gener
              mini=0
              maxi=0
              minr=epsilo
              maxr=10.
              contrs=1
              type=1
              call innum('Donnez le H local de ce point: '
     +        ,hloc,intg,bool,type,contrs,mini,maxi,minr,maxr)
              nextr1=nupt(gauche,i)
              nextr1=refpts(gauche,nextr1)
              write(label,813)nextr1,coefhl*hloc
813         format(1x,i4,1x,g13.6,'      $    NUMPIN,H_LOCAL  POINT  $')
            elseif(bd(0,i).eq.arc)then
c                             ===
c             calcul du h local (distance entre les points intermediaire
              hloc=sqrt((bd(3,i)-bd(1,i))**2+(bd(4,i)-bd(2,i))**2)
              hloc=abs(hloc*bd(5,i)/nbnode(i))
              nextr1=refpts(gauche,nuref1(gauche,i))
              nextr2=refpts(gauche,nuref2(gauche,i))
c             nextr1=refpts(gauche,adp1(i))
c             nextr2=refpts(gauche,adp2(i))
              write(label,814)nextr1,coefhl*hloc
              write(label,814)nextr2,coefhl*hloc
c             boucle pour decrire les points intermediaires sur l'arc
              do 70 j=1,nbnode(i)-2
                write(label,814)refpts(gauche,nupt(gauche,i)+j-1)
     +                         ,coefhl*hloc
70            continue
814         format(1x,i4,1x,g13.6,'        $    NUMPIN,H_LOCAL  ARC  $')
            elseif(bd(0,i).eq.segmen)then
c                             =======
c             calcul du h local (distance entre les points intermediaire
              hloc=sqrt((bd(3,i)-bd(1,i))**2+(bd(4,i)-bd(2,i))**2)
     +             /nbnode(i)
              nextr1=refpts(gauche,nuref1(gauche,i))
              nextr2=refpts(gauche,nuref2(gauche,i))
c             nextr1=refpts(gauche,adp1(i))
c             nextr2=refpts(gauche,adp2(i))
              write(label,815)nextr1,coefhl*hloc
              write(label,815)nextr2,coefhl*hloc
c             boucle pour decrire les points intermediaires sur le segme
              do 80 j=1,nbnode(i)-2
                write(label,815)refpts(gauche,nupt(gauche,i)+j-1)
     +                         ,coefhl*hloc
80            continue
815         format(1x,i4,1x,g13.6,'   $    NUMPIN,H_LOCAL   SEGMENT  $')
            elseif(bd(0,i).eq.spline)then
c                             ======
c             calcul du h local (distance entre les points intermediaire
              pt=bd(2,i)
              hloc=0.
              xc(1)=bd(1,car(pt))
              yc(1)=bd(2,car(pt))
82            continue
              if(pt.ne.nil)then
                xc(2)=bd(1,car(pt))
                yc(2)=bd(2,car(pt))
                hloc=hloc+sqrt((xc(1)-xc(2))**2+(yc(1)-yc(2))**2)
                xc(1)=xc(2)
                yc(1)=yc(2)
                pt=cdr(pt)
                goto 82
              endif
              hloc=hloc/nbnode(i)
              nextr1=refpts(gauche,nuref1(gauche,i))
              nextr2=refpts(gauche,nuref2(gauche,i))
c             nextr1=refpts(gauche,adp1(i))
c             nextr2=refpts(gauche,adp2(i))
              write(label,816)nextr1,coefhl*hloc
              write(label,816)nextr2,coefhl*hloc
c             boucle pour decrire les points intermediaires sur le segme
              do 81 j=1,nbnode(i)-2
                write(label,815)refpts(gauche,nupt(gauche,i)+j-1)
     +                         ,coefhl*hloc
81            continue
816         format(1x,i4,1x,g13.6,'   $    NUMPIN,H_LOCAL   SEGMENT  $')
            endif
 
            pt1=cdr(pt1)
            goto 2006
          endif
        endif
 
c       verification que dans la liste tete il n'y a pas deux fois le me
c        element
        pt1=cdr(tete)
2010    continue
        if(pt1.ne.nil)then
          pt2=cdr(tete)
2011      continue
          if(pt2.ne.nil)then
            if(pt2.ne.pt1.and.car(pt1).eq.car(pt2))then
              call scrtch('ERREUR: DEUX FOIS LE MEME ELEMENT DE BD'
     +                 )
              print*,'GENERE: 2 FOIS LE MEME ELEMENT DE BD:',car(pt1)
              call ligh3(-1,-1,coloro)
              call thick(epais)
              call draw(bd(0,car(pt1)))
              call thick(mince)
c              if(label.ne.6)then
c                rewind label
c                close (label)
c              endif
c              call bd3bd2
c              return
            endif
            pt2=cdr(pt2)
            goto 2011
          endif
          pt1=cdr(pt1)
          goto 2010
        endif
 
        call freel(tete)
        ptt=cdaaar(ptdomn)
        if(car(ptt).eq.triang)then
c       generation de la demande de regulation dans le cas des triangles
        do 887 i=1,3
          if(.not.nusd(i))then
            write(label,888)niv
     +                 ,impres,niv,i
888         format(1x,'REGU  $ ON REGULARISE LA S.D. DE NIVEAU:',i3,' $'
     +          ,/,3(1x,i3))
            nusd(niv)=.false.
            nusd(i)=.true.
            niv=i
            goto 886
          endif
887     continue
886     continue
        endif
 
        nbdomn=nbdomn+1
c       generation du recollement
        if(nbdomn.eq.1)then
          nulast=niv
        else
          nbdomn=1
          do 809 i=1,3
             if(.not.nusd(i))then
               write(label,*)
     +'$  RECO  IMPRE IN_NIVO1 IN_NIVO2 OUT_NIVO3 EPS IOPT NBNNF NBNNSD'
               write(label,807)impres,nulast,niv,i,epsilo,1,0,0
     +                        ,impres,1,nulast
     +                        ,impres,1,niv
807            format(1x,'RECO',/,4(1x,i3),1x,f8.6,3(1x,i3),/,
     +                1x,'TUER',/,2(1x,i3),/,1x,i3,/,
     +                1x,'TUER',/,2(1x,i3),/,1x,i3)
               nusd(nulast)=.false.
               nusd(niv)   =.false.
               nulast=i
               nusd(nulast)=.true.
               goto 812
             endif
809       continue
812       continue
        endif
 
 
c       sous domaine suivant
        ptdomn=cdr(ptdomn)
        goto 1001
      endif
 
 
c     generation du 'sauv' et du 'dess'
      write(label,805)nulast
     +            ,impres,nulast,0,nnnopo
805   format(1x,'SAUV   $  ON SAUVE LA S.D. DE NIVEAU:',i3,'   $'
     +          ,/,3(1x,i3),1x,60a)
 
c     on demande le dessin sur le terminal par defaut (1) 
      write(label,810) 1,0,1,0,0,nulast,0,nulast
810   format(1x,'DESS       $     SUR LE TERMINAL :',i3,1x,i3
     +,/,1x,i3,1x,i3,1x,i3,1x,i3
     +,'  $ ON DESSINE AVEC L''OPTION',i3,'LA S.D. DE NIVEAU:',i3
     +,'   $'   )
 
c     fin de generation
      write(label,'(3A)')'FIN'
 
      if(label.ne.6)then
        close (label)
      endif
 
c     raz des points generes
      do 8765 i=finbd+1,mxbd
        bd(0,i)=vide
8765  continue
 
      call bd3bd2
      return
9999  continue
      close (label)
      call scrtch(' ERREUR d''ecriture du data de apnopo')
      print *,' ERREUR d''ecriture du data de apnopo'
      goto 9001
      end
