      subroutine perifd(icodop,v1,v2,v3,i1,i2,i3,ich,string)
      real v1(*),v2(*),v3(*)
      integer ich(*),icodop,i1,i2,i3
      character *(*) string
c--------------------------------------------------
c     periferiques f3d pour laser printer postscript
c                      pour printer postscript couleur
c     version 3.04
c     GPM2 Grenoble Fevrier 91
c     C. JOSSEROND
c--------------------------------------------------
      save
c
      character*13  cvreel
      external cvreel

      integer j,kk,lr,lv,lb,ll,l
      character*255 strng
      integer type,type1,coltrt,colfac,colold,nudess,i
c     texte a afficher
      real pi
      parameter (pi=3.141592653)
      character*100 blank
      integer maxcot
      parameter(maxcot=200)
 
c
c     common pour la subroutine ilaser
      common/f3dlas/stream,xmax,ymax
      integer stream
      real xmax,ymax,xpapier,ypapier
c
      character*3 cliph
      character namfil*256
      integer sizef
c     table de couleur
      integer nbcolo,maxcolo
c     nombre de couleurs sur un cote du cube
      integer sizcub
      parameter(sizcub=16)
      parameter(maxcolo=sizcub*sizcub*sizcub)
      integer ib,iv,ir
      real r(0:maxcolo-1),v(0:maxcolo-1),b(0:maxcolo-1)
      real rr,vv,bb,grey
c     interpretation des couleurs
      real taille,epais,epais1,oltail
      double precision sens,oldsen
      real deltax,deltay,nx,ny
      real xf(maxcot),yf(maxcot)
      logical fac,parien,horiz,kadre,dlf,grist,grisf,logo,imp,fcolor
      logical paper
      character*3 forma
      character*16 printer_name
      character*26 printer
      integer indx,jeux,oldjeu
      integer longg
      external longg
      real epsc
      data epsc/0.015625/ 
c
c    ccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccccc
c      ccccc
c
c      PRINT*,'PERIFD: ICODOP=',ICODOP
      if(icodop.gt.1 .and. stream.eq.0) return ! on n'a pas trouve d'etiquette
C      PRINT*,'PERIFD: ICODOP=',ICODOP
      goto(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21,22,
     +     23,24,25,26,27,28,29,30,31,32,33,34,35,36),icodop
c     interrogation du device
      if(icodop.lt.0)then
c        impression dans i1= numero d'ordre
        if(    icodop.eq.-1)then
          call wchari(i1,'POSTSCRIPT    Version 3.04')
          return
        elseif(icodop.eq.-2)then
12345     continue
          strng(1:)=' '
          ich(1)=1
c         lecture des options utilisateur ou demande de help            
          call rchars(
     +         'Options ( ? pour le help) '                             #FR
c    +         'Options ( ? for the help) '                             #GB
     +         ,strng,ich(1))
c          ich(1)=min(ich(1),len(strng),len(string))
          if(index(strng(1:ich(1)),'?').ne.0)then
c           IMPRESSION DU HELP
            call psopts(0,strng(1:ich(1)),xmax,ymax,horiz,kadre,logo
     +         ,dlf,imp,grist,grisf,fcolor,paper,xpapier,ypapier,namfil
     +         ,sizef,maxcolo,forma,printer_name)
            goto 12345
          endif
          string(1:ich(1))=strng(1:ich(1))
          return
        elseif(icodop.eq.-3)then
c         parametres par defauts ( sans dialogue)
          ich(1)=1
c          ich(2)=0
c          ich(3)=0
          string(1:1)=' '
          return
        endif
      endif
      print*,'ERREUR PERIFD LASER PRINTER. CODOP INCONNU',icodop        #FR
c     print*,'ERROR PERIFD LASER PRINTER. UNKNOWN OPERATING CODE',icodop#GB
      return
 
1     continue
c     initialisation
      blank(1:)=' '
c         string= texte des options utilisateur
c     decodage des options utilisateur contenues dans string
c      print*,'Postscript : options:"',strng(1:ich(1)),'"'
C      ich(1)=min(ich(1),len(strng),len(string))
      strng(1:ich(1))=string(1:ich(1))
      call psopts(1,strng(1:ich(1)),xmax,ymax,horiz,kadre,logo
     +     ,dlf,imp,grist,grisf,fcolor,paper,xpapier,ypapier
     +     ,namfil,sizef,maxcolo,forma,printer_name)
c     table de couleur du blanc au noir
c     met a jour la table de couleur de l'imprimante r,v,b
c     la couleur du fond (0) est le blanc la derniere couleur est le
c       noir
      if(fcolor)then
        j=0
        do 1030 ir=sizcub-1,0,-1
           do 1020 iv=sizcub-1,0,-1
              do 1010 ib=sizcub-1,0,-1
                 r(j)=float(ir)/(sizcub-1)
                 v(j)=float(iv)/(sizcub-1)
                 b(j)=float(ib)/(sizcub-1)
                 j=j+1
 1010         continue
 1020      continue
 1030   continue
        nbcolo=maxcolo
        print*,'table de couleur en couleur nbcolo=',nbcolo             #FR
c       print*,'color table: number of colors nbcolo=',nbcolo           #GB
      elseif(grisf.or.grist)then
        j=0
        do 1040 i=maxcolo-1,0,-1
C le fond est blanc
          r(j)=float(i)/(maxcolo-1)
          v(j)=float(i)/(maxcolo-1)
          b(j)=float(i)/(maxcolo-1)
          j=j+1
1040    continue
        nbcolo=maxcolo
        print*,'table de couleur en gris nbcolo=',nbcolo                #FR
c       print*,'grey color table: number of colors=',nbcolo             #GB
      else
c       noir et blanc    fond blanc
        r(0)=1.
        v(0)=1.
        b(0)=1.
        r(1)=0.
        v(1)=0.
        b(1)=0.
        nbcolo=2
        print*,'table de couleur en bw nbcolo=',nbcolo                  #FR
c       print*,'b/w color table: number of colors=',nbcolo              #GB
      endif
      call getunf(stream,namfil,'.ps')
      if(stream.eq.0) return
      sizef=longg(namfil)
      print*,'Generation sur fichier "',namfil(1:sizef)
     +      ,'"    etiq=',stream
      if(horiz) then
        call inprfd (stream,kadre,logo,xmax,ymax,90.,xpapier,ypapier)
      else
        call inprfd (stream,kadre,logo,xmax,ymax,0.,xpapier,ypapier)
      endif
      epais = -1.
      epais1=0.1
      type = 0
      type1 = 0
c     traits noirs
      coltrt = nbcolo-1
      colold = -1
c     faces blanches
      colfac = 0
      fac=.false.
      nudess = 1
      write (stream,'(a,i8)') '%  Dessin : ',nudess
c      write (stream,'(a,2i8)') '%%Page: ',nudess,nudess
      cliph='inc'
      parien = .false.
      taille=0.3
      deltax = 0.
      deltay = 0.
      sens=0.
      jeux=0
      oltail=taille
      oldsen=sens
      oldjeu=jeux
      write(strng,'(i2)') jeux
      l = 4
      strng(l:) = cvreel(sens*180/pi,ll)
      l = l + ll
      strng(l:) = cvreel(taille,ll)
      l = l + ll
      write(stream,'(a,a)') strng(1:l),'ldf'
      if(  abs(r(coltrt)-b(coltrt)).le.epsc
     +.and.abs(r(coltrt)-v(coltrt)).le.epsc)then
         l = 1
         strng = cvreel(r(coltrt),lr)
         l = l + lr + 1
         write(stream,'(a,a)') strng(1:l),'stg '
      else
         l = 1
         strng = cvreel(r(coltrt),lr)
         l = l + lr + 1
         strng(l:) = cvreel(v(coltrt),lv)
         l = l + lv + 1
         strng(l:) = cvreel(b(coltrt),lb)
         l = l + lb + 1
         write(stream,'(a,a)') strng(1:l),'stc '
      endif
!     epaisseur  et type de trace
      write(stream,'(a)') '0.01 0 dte' 
      return
c
2     continue
c     caracteristiques graphiques
c     i1=intensitee
c     i2=clignotement
c     i3=couleur
      if(i3.lt.0)then
        return
      endif
      colfac = min(nbcolo-1,i3)
      coltrt = colfac
2222  continue
        if(.not.grist)then
c         traits b/w
          if(coltrt.ne.0)then
c           noir
            coltrt=nbcolo-1
          else
c           blanc
            coltrt=0
          endif
        endif
        if(.not.grisf)then
c         faces b/w
          if(colfac.ne.0)then
c           noir
            colfac=nbcolo-1
          else
c           blanc
            colfac=0
          endif
        endif
c      print*,'coltrt=',coltrt,' i3=',i3
      if(coltrt.ne.colold) then
        colold = coltrt
        if(  abs(r(coltrt)-b(coltrt)).le.epsc
     +  .and.abs(r(coltrt)-v(coltrt)).le.epsc)then
         l = 1
         strng = cvreel(r(coltrt),lr)
         l = l + lr + 1
         write(stream,'(a,a)') strng(1:l),'stg '
c         print*,' STG ',strng(1:l),' colold=',colold
        else
         l = 1
         strng = cvreel(r(coltrt),lr)
         l = l + lr + 1
         strng(l:) = cvreel(v(coltrt),lv)
         l = l + lv + 1
         strng(l:) = cvreel(b(coltrt),lb)
         l = l + lb + 1
         write(stream,'(a,a)') strng(1:l),'stc '
        endif
      endif
      return
c
3     continue
c     type trace des lignes
c     i1=type trace (si <0 on ne trace pas la ligne ou le texte)
c     v1(1) = epaisseur du trait en millimetres   (si <0 on ne le prend pa
      if(i1.ge.0)then
        type1 = mod(i1,5)
      else
        type1 = i1
      endif
      if(v1(1).ge.0.) then
        epais1 = min(max(0.,v1(1)),99.)
        if(epais1.lt.0.35)then
          jeux=0
        elseif(epais1.lt.0.7)then
          jeux=4
        else
          jeux=25
        endif
      endif
      return
c
4     continue
c     ligne
c     v1,v2  extremites de la ligne (real)
      parien = .true.
      if(fac) then
        indx=indx+1
        if(indx.le.maxcot) then
         if(indx.eq.1)then
           xf(indx)=v1(1)
           yf(indx)=v1(2)
           indx = indx + 1
         endif
         xf(indx)=v2(1)
         yf(indx)=v2(2)
        endif
      else
        l=1
cx        if(coltrt.ne.colold) then
cx          if(coltrt.ge.(nbcolo-1)) then
cx            coltrt=0
cx          endif
cx          colold = coltrt
cx          strng = cvreel(r(coltrt),lr)
cx          l = l + lr + 1
cx          strng(l:) = cvreel(v(coltrt),lv)
cx          l = l + lv + 1
cx          strng(l:) = cvreel(b(coltrt),lb)
cx          l = l + lb + 1
cx          strng(l:) ='stg '
cx          l = l + 4
cx        endif
        if(type.ne.type1.or.epais1.ne.epais) then
          type = type1
          epais = epais1
          strng(l:) = cvreel (epais,ll)
          l=l+ll
          write (strng(l:l+6),'(i2,a5)') type,' dte '
          l=l+7
        endif
        strng(l:) = cvreel (v1(1),ll)
        l=l+ll
        strng(l:) = cvreel (v1(2),ll)
        l=l+ll
        strng(l:) = cvreel (v2(1),ll)
        l=l+ll
        strng(l:) = cvreel (v2(2),ll)
        l=l+ll
        if(type.gt.0)then
          strng(l:)='sge'
        else
          strng(l:)='sgm'
        endif
        l = l + 2
        write(stream,'(a)') strng(1:l)
      endif
      return
c
5     continue
c     texte
c     i1=nombre de caracs
c     v1=position du texte
c     string=text
      if(type.lt.0) return
      parien = .true.
cxc      if(coltrt.ne.colold) then
cx        coltrt = 0
cx        colold = coltrt
cx        l = 1
cx        strng = cvreel(r(coltrt),lr)
cx        l = l + lr + 1
cx        strng(l:) = cvreel(v(coltrt),lv)
cx        l = l + lv + 1
cx        strng(l:) = cvreel(b(coltrt),lb)
cx        l = l + lb + 1
cx        write(stream,'(a,a)') strng(1:l),'stg '
cxc      endif
      if(i1.eq.1) then
c       cas des caracteres centres
        if(string(1:1).eq.'+')then
          write(stream,*) v1(1),v1(2),taille*.125,' croixplus'
        elseif(string(1:1).eq.'*')then
          write(stream,*) v1(1),v1(2),taille*.125,' croixetoile'
        elseif(string(1:1).eq.'O')then
          write(stream,*) v1(1),v1(2),taille*.25,' rond'
        elseif(string(1:1).eq.'o')then
          write(stream,*) v1(1),v1(2),taille*.125,' rond'
        elseif(string(1:1).eq.'0')then
          write(stream,*) v1(1),v1(2),taille*.25,' rond'
        elseif(string(1:1).eq.'x')then
          write(stream,*) v1(1),v1(2),taille*.125,' croixx'
        elseif(string(1:1).eq.'X')then
          write(stream,*) v1(1),v1(2),taille*.25,' croixx'
        elseif(string(1:1).eq.'.')then
          write(stream,*) v1(1),v1(2),taille*.1,' rondfill'
        else
         goto 5010
        endif
        return
      endif
5010  continue
c     positionnement du texte
c     affichage de la chaine
      l = 1
      if(sens.ne.oldsen.or.taille.ne.oltail.or.jeux.ne.oldjeu)then
        oltail=taille
        oldsen=sens
        oldjeu=jeux
        write(strng,'(i2)') jeux
        l = 4
        strng(l:) = cvreel(sens*180/pi,ll)
        l = l + ll
        strng(l:) = cvreel(taille,ll)
        l = l + ll
        strng(l:)='ldf '
        l = l + 4
      endif
      nx=-sin(sens)*deltay*taille
      ny= cos(sens)*deltay*taille/1.8
      strng(l:) = cvreel(v1(1)-nx,ll)
      l = l + ll
      strng(l:) = cvreel(v1(2)-ny,ll)
      l = l + ll
      strng(l:) = cvreel(deltax,ll)
      l = l + ll
      write(stream,'(a)') strng(1:l)
      call spstg(string(1:i1),strng,i)
      write(stream,'(4(a))') '(',strng(1:i),') dwrstring'
      return
 
6     continue
c     debut as
c     i1=nom
 
      return
7     continue
c     fin as
 
      return
8     continue
c     caracteristique de trace du texte
c     v1(1)=taille du texte en centimetres
c     v2(1)=sens trace du texte  en fraction de pi/2.
c     i1=jeux
      if(i1.eq.0)then
        if(epais1.lt.0.35)then
          jeux=0
        elseif(epais1.lt.0.7)then
          jeux=4
        else
          jeux=25
        endif
      else
        jeux=mod(abs(i1),36)
      endif
c     car postscript demande la hauteur
      if(v1(1).gt.0.) taille=v1(1)*1.66
      sens=v2(1)*pi*0.5
      return
c
9     continue
c     debut de facette
      fac=.true.
      indx=0
c     on utilise les niveaux de gris pour les facettes
      return
c
10    continue
c     fin de facette
      if(fac.and.indx.gt.0)then
        if(indx.gt.maxcot) then
          print *,'####f3d perifd: attention la facette a plus'
     +           ,' de ',maxcot,' cotes. on la tronque'
        endif
        l = 4
        strng = 'dc '
        do 1050 i = 1,min(maxcot,indx)
         strng(l:) = cvreel (xf(i),ll)
         l =l+ll
         strng(l:) = cvreel (yf(i),ll)
         l =l+ll
         if(l.gt.80) then
          write (stream,'(a)') strng(1:l-1)
          l = 1
          strng = ' '
        endif
1050    continue
        write (stream,'(a,1x,f5.3,1x,f5.3,1x,f5.3,1x,a)') strng(1:l)
     +        ,r(colfac),v(colfac),b(colfac),'fc'
        fac=.false.
      endif
      return
c
11    continue
c     clean de l'ecran (on imprime et on nettoie)
      if(parien) then
        nudess = nudess + 1
        write (stream,'(a,i8)') '%  Dessin : ',nudess
c          write (stream,'(a,2i8)') '%%Page: ',nudess,nudess
        write (stream,'(a)') 'newdessin'
      endif
      parien = .false.
      return
 
12    continue
c     display du segment  (on imprime et on ne nettoie pas)
c     ich=nom du segment ich(1),ich(2),ich(3)
      if(parien) then
        write (stream,'(a)') 'showdessin {gsave copypage grestore} if'
      endif
      parien = .false.
      return
 
13    continue
c     open du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
      return
 
14    continue
c     close
      return
 
15    continue
c     kill du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
16    continue
 
c     remove du segment
c     ich=nom du segment ich(1),ich(2),ich(3)
      return
 
17    continue
c     renvoie les valeurs du onto dans v1
c     onto= taille de l'ecran en centimetres (xmin,xmax,ymin,ymax)
      v1(1)=0.
      v1(2)=xmax
      v1(3)=0.
      v1(4)=ymax
      return
c
18    continue
c     teste si le segment existe
c     ich=nom du segment ich(1),ich(2),ich(3)
c     renvoie dans i2 :
c            0 si nom existe
c            #0 si nom n'existe pas
      return
c
19    continue
c     renvoie le nom du segment suivant
c     en entree:
c       i1=1 initialisation de la recherche des noms
c       i1=0 nom suivant
c     en sortie:
c       i2=0 si la cle suivante existe
c       i2=1 s'il n|y a plus de cle
c       ich(1)..(3) =nom de la cle
 
20    continue
c     update des modifications  (on imprime et on ne nettoie pas)
c      if(parien.and.show) then
c        write (stream,'(a)') 'showdessin {gsave copypage grestore} if'
c      endif
      return
c
21    continue
c     fin   ENDDEV   (on imprime)
       if(parien) then
          write (stream,'(a)') 'newdessin'
       endif
      write (stream,'(a)') '%%Trailer'
      write (stream,'(a,i8)') '%%Pages: ',nudess
      write (stream,'(a)') 'finf3d end'
      close (stream)
      if(printer_name .eq. ' ')then
        printer=' '
      else
        printer=' -printer '//printer_name
      endif
      if(.not.imp)then
       call wchars('le PostScript est dans ' // namfil(1:sizef))        #FR
c      call wchars('the PostScript code is in file ' // namfil(1:sizef))#GB
       call wchars('--------------------------------------------------')
      elseif(dlf) then
       call wchars('Impression et destruction de '//namfil(1:sizef))    #FR
c      call wchars('Printing then deleting of '//namfil(1:sizef))       #GB
       call wchars('--------------------------------------------------')
       
       if(fcolor)then ! sortie couleur
         if(paper)then ! sortie sur papier
           call exec('prf_f3d  -color -paper -nc -d '
     +         //printer//namfil(1:sizef))
         else ! sortie sur transparent
           call exec('prf_f3d  -color -slide -nc -d '
     +         //printer//namfil(1:sizef))
         endif
       else ! sortie noir et blanc
         call exec('prf_f3d  -nc -'//forma//' -d '
     +         //printer//namfil(1:sizef))
       endif
      else
       call wchars('Impression sans destruction de '//namfil(1:sizef))  #FR
c      call wchars('Printing without deleting of '//namfil(1:sizef))    #GB
       call wchars('--------------------------------------------------')
       if(fcolor)then ! sortie couleur
         if(paper)then ! sortie sur papier
           call exec('prf_f3d  -color -nc -nd '
     +         //printer//namfil(1:sizef))
         else ! sortie sur transparent
           call exec('prf_f3d  -color -slide -nc -nd '
     +         //printer//namfil(1:sizef))
         endif
       else ! sortie noir et blanc
         call exec('prf_f3d  -nc -'//forma//' -nd '
     +         //printer//namfil(1:sizef))
       endif
      endif
      parien = .false.
      return
c
22    continue
c     stereo  input:  i1=1 (on)     i1=0 (off)
c             output: i2=0 ok on fait la stereo
c                     i2-=0 on ne peut pas faire
      i2=-1
      return
 
23    continue
c      inqcol: renvoie dans v1(1),v2(1),v3(1) [0...1] le r,v,b courant
       v1(1)=r(colfac)
       v2(1)=v(colfac)
       v3(1)=b(colfac)
       return
 
24    continue
c     setcol: force v1(1),v2(1),v3(1) [0...1] comme couleur courante
      if(fcolor)then
        ir=min(sizcub-1,max(0,nint(v1(1)*(sizcub-1))))
        iv=min(sizcub-1,max(0,nint(v2(1)*(sizcub-1))))
        ib=min(sizcub-1,max(0,nint(v3(1)*(sizcub-1))))
        colfac=(sizcub*sizcub)*(sizcub-1-ir)
     +                + sizcub*(sizcub-1-iv)
     +                       + (sizcub-1-ib)
        coltrt=colfac
      else
        rr=min(max(0.,v1(1)),1.)
        vv=min(max(0.,v2(1)),1.)
        bb=min(max(0.,v3(1)),1.)
        if(grisf)then
          grey=max(rr,vv,bb) ! pour eclaicir pour HOUMAN
          colfac=nbcolo-1-nint(grey*(nbcolo-1))
        else
          if((rr+vv+bb).eq.3.)then
            colfac=0
          else
            colfac=nbcolo-1
          endif
        endif
        if(grist)then
          grey=rr*0.3 + vv*0.59 + bb*0.11
          coltrt=nbcolo-1-nint(grey*(nbcolo-1))
        else
          if((rr+vv+bb).eq.3.)then
            coltrt=0
          else
            coltrt=nbcolo-1
          endif
        endif
      endif
      goto 2222
 
25    continue
c     inbcol: renvoie dans i1 le nombre de couleurs possibles
       i1=nbcolo
      return
 
26    continue
c     settbc: in:
c              v1(1:),v2(1:),v3(1:),i1,i2
c             out:
c              i3
c             force v1(1:i2-i1+1),v2(1:i2-i1+1),v3(1:i2-i1+1) [0..1]
c       dans la table de couleur
c                   entre les indices i1 et i2 inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             renvoie i3=0 si table modifiable sinon i3=-1
c        print*,'perifd table de couleur non modifiable'
        i3=-1
      return
 
27    continue
c     inqtbc: in:
c               i1,i2
c             out
c               v1(1:),v2(1:),v3(1:)
C             renvoie dans v1(1:),v2(1:),v3(1:) [0...1]
C             la table de couleur courante entre les indices i1 et i2
c       inclus
c             les indices i1 et i2 varient entre 0 et nbcolo-1
c             on renvoie i2-i1+1 valeurs
c             remarque: pour i1=0 on a la couleur du fond
       j=0
       do 2701 i=min(max(i1,0),nbcolo-1),min(max(i2,0),nbcolo-1)
         j=j+1
         v1(j)=r(i)
         v2(j)=v(i)
         v3(j)=b(i)
2701   continue
      return
 
28    continue
c--------  clip hard ------------
c     v1(1:4) = xmin,xmax,ymin,ymax
c     i1 = 1 => clip
c     i1 = 0 => pas de clip
      if(i1.eq.1.and.cliph.eq.'inc') then
        l = 1
        strng(l:) = cvreel (v1(1),ll)
        l=l+ll
        strng(l:) = cvreel (v1(2),ll)
        l=l+ll
        strng(l:) = cvreel (v1(3),ll)
        l=l+ll
        strng(l:) = cvreel (v1(4),ll)
        l=l+ll
        strng(l:)='hdc'
        l = l + 2
        write(stream,'(a)') strng(1:l)
        cliph='hdc'
      elseif(cliph.eq.'hdc')then
        write(stream,'(a)') 'inc'
        cliph='inc'
      endif
      return
 
29    continue
c     inqfac: i1=0 si effacement selectif
      i1=0
      return
 
30    continue
c     inqcur: i1=0 si existe des entrees
      i1=1
      return
 
31    continue
c     inqmqt: i1=0 si qualitee max du text est hard_ware
c             i1=1 si qualitee max du text est soft_ware
      i1=0
      return
 
32    continue
c     ctrtxt centrage des txtc v1(1) => deltax,  v(2)=deltay
      deltax = v1(1)
      deltay = v1(2)
      return
 
33    continue
c      inquire du nombre maxi de segments geres---------- ( S.P. INQSGM)
c         out: i1=nombre maxi de segments geres ( 0= aucun )
c     si i1 >0 cela signifie que l'on gere correctement TOUTES les
c       instructions:
c                                                       ======
c                   12   dsplay
c                   13   openg
c                   14   closeg
c                   15   kill
c                   16   removg
c                   18   inqexs
c                   19   inqnxs
       i1=0
      return
 
34    continue
c     inqnco : renvoie dans i1 le numero de la couleur courante
      i1=colfac
      return
 
35    continue
c     hardcopy ( i1 =choix  1 | 2 )
c     pas de hardcopy
      call wchars('pas de hard-copy pour perifd!')                      #FR
c     call wchars('no hard-copy for perifd!')                           #GB
      return
 
36    CONTINUE
C     COMMENTAIRE
c     calcul de la longueur
      do kk=i1,2,-1 
        if(string(kk:kk) .ne. ' ') goto 3600
      enddo
 3600 continue
      j= (len(blank)/2) - (kk/2)
      j=max(j,1)
      write(stream,'(a,a,a)') '%', blank(1:j), string(1:kk)
      RETURN
      end
