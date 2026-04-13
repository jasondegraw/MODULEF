      subroutine ilaser(infile,pos,delta,pnt,cadre)
      character *(*) infile
      integer pnt(2),cadre(2)
      real pos(2),delta(2)
c
c    but:
c      lit dans le fichier infile une image grisee
c      on en prend une sous image delimitee par pnt(1),pnt(2)
c        et cadre(1),cadre(2)
c      on l'affiche dans un rectangle positionne en pos(1),pos(2) en
c       c.m.
c      de cote delta(1),delta(2) en c.m.
c      l'image est decrite de la premiere ligne de scan a la derniere
c      les lignes sont numerotees de 1 a n.
c      dans chaque ligne les pixels sont numerotes de 1 a m.
c      les pixels ont des valeurs 0 ... 255
c      point est la position en haut a gauche de la sous image
c            pnt(1)=numero du pixel dans la ligne (>=1)
c            pnt(2)=numero de la ligne            (>=1)
c      cadre donne les dimentions de la sous image
c            cadre(1)=nombre de pixels (si <0 on prend toute la ligne)
c            cadre(2)=nombre de lignes (si <0 on prend toutes les
c       lignes)
c
c      FORMAT du fichier:
c         nombre de pixels par scan line , nombre de scan lines
c         format de lecture de l'image entre '
c         les pixels dans le format precedement defini
c
c     common pour la subroutine ilaser
      common/f3dlas/stream,xmax,ymax
      integer stream
      real xmax,ymax
c
      integer unit,ios,nbpix,nbscn,nbpix1,nbscn1,n,i,point(2)
      integer maxpix
      parameter(maxpix=32766)
      integer ligne(maxpix)
      logical bool
      character infor*32
 
      call wchars('ilaser:ne marche que pour device PostScript')
      if(pos(1).gt.xmax.or.pos(2).gt.ymax)then
        call wchars('ilaser:erreur image en dehors de la feuille')
        return
      endif
c      recherche d'une etiquette de libre
      unit=95
1     continue
      inquire(unit=unit,opened=bool)
      if(bool)then
        unit=unit-1
        if(unit.le.6)then
         call wchars('ilaser:fatal erreur pas d''etiquette libre')
         return
        endif
        goto 1
      endif
c      open(unit,file=infile,form='formatted',status='old',
c     +        iostat=ios,recl=4*maxpix)
      open(unit,file=infile,form='formatted',status='old',
     +        iostat=ios)
      if(ios.ne.0)then
        print*,'ilaser:nom de fichier inconnu:',infile
        return
      endif
c     lecture du nombre de pixels par scan line et du nombre de scan
c       lines
c     ==================================================================
c      ==
      read(unit,*)nbpix,nbscn
          print*,'ilaser:nbpix=',nbpix,' nbscn=',nbscn
c     lecture du format de lecture de l'image
c     =======================================
      read(unit,*)infor
      call wchars('ilaser:format de lecture:'//infor(1:11))
 
c     verification que la sous image est dans l'image
      point(1)=max(pnt(1),1)
      point(2)=max(pnt(2),1)
      if(cadre(1).gt.0)then
        nbpix1=min(cadre(1),nbpix-point(1)+1,maxpix)
      else
        nbpix1=min(nbpix-point(1)+1,maxpix)
      endif
      if(cadre(2).gt.0)then
        nbscn1=min(cadre(2),nbscn-point(2)+1)
      else
        nbscn1=nbscn-point(2)+1
      endif
      print*,'ilaser:nbpix1=',nbpix1,' nbscn1=',nbscn1
      if(nbpix1.le.0.or.nbscn1.le.0)then
        call wchars('ilaser:erreur sous image nulle')
        close (unit)
        return
      endif
 
      write(stream,*)'gsave initclip'
      write(stream,*)'/posx',pos(1),' def % position en x du dessin'
      write(stream,*)'/posy',pos(2),' def % position en y du dessin'
      write(stream,*)'/deltax',delta(1),' def % taille en x en c.m.'
      write(stream,*)'/deltay',delta(2),' def % taille en y en c.m.'
      write(stream,*)'/scan_length',nbpix1,' def % nombre de pixels'
      write(stream,*)'/scanlines',nbscn1,' def % nombre de scan lines'
      write(stream,*)'/sx scan_length deltax div def % echelle en x'
      write(stream,*)'/sy scanlines deltay div def % echelle en y'
      write(stream,*)'/picstr',nbpix1
     +              ,' string def % defini une chaine tampon'
c       appel de image
      write(stream,*)'scan_length scanlines 8 '
      write(stream,*)'[sx   0   0   sy neg   '
     +              ,'posx neg sx mul   posy deltay add sy mul  ] '
      write(stream,*)'{currentfile picstr readhexstring pop} image  '
 
c     lecture sur unit de l'image et ecriture sur stream de la sous
c       image
      n=0
99    continue
      n=n+1
c      print*,'n=',n,' point(2)=',point(2),' nbscn1=',nbscn1
      read(unit,infor,err=1000,end=1001)(ligne(i),i=1,nbpix)
      if(n.ge.point(2))then
       write(stream,'(64z2.2)')(ligne(i),i=point(1),point(1)+nbpix1-1)
      else
        goto 99
      endif
98    continue
      if(n.lt.point(2)+nbscn1-1)then
        goto 99
      else
        write(stream,*)'grestore'
        close (unit)
        return
      endif
 
1000  continue
      print*,'ilaser:erreur de lecture a la ligne:',n
      write(stream,'(64z2.2)')(ligne(i),i=point(1),point(1)+nbpix1-1)
      goto 98
 
1001  continue
      print*,'ilaser:erreur end of file a la ligne:',n
      write(stream,'(64z2.2)')(ligne(i),i=point(1),point(1)+nbpix1-1)
      goto 98
      end
