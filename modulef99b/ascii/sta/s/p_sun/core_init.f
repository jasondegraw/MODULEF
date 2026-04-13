      subroutine core_init(nbcolo)
c***********************************************************************
c****          subroutine core_init
c****          ----------------------
c***********************************************************************
c****    but:         initialiser le logiciel suncore
c****    ----
c****
c****    parametre de sortie:
c****    --------------------
c****    vsurf        tableau decrivant la surface utilisee
c***********************************************************************
c****    programmeur:    m. lapointe
c                        a. golgolab inria fevrier 1989
c***********************************************************************
      include '/usr/include/f77/usercore77.h'
      integer vsurf
      common /sunsurf/ vsurf(vwsurfsize), xysun(16)
      character*20 vsurfname
      character*40 posit
      integer pposit(1)
      integer  cgpixwindd,pixwindd,selectvwsurf,createtempseg,nbcolo
      external cgpixwindd,pixwindd
c
      integer i
c
c     initialiser a zero la structure vsurf
c     -------------------------------------
      do 10 i = 1,vwsurfsize
      vsurf(i) = 0
10    continue
c
c     initialize suncore graphic package
c     ----------------------------------
c      call getviewsurface(vsurf)
      if (initializecore(basic, synchronous, twod) .ne. 0 )
     .    call core_error('erreur initialisecore',*100)
c
c met sur la meme fenetre, sans creer de fenetre graphique :
c     if (getviewsurface(vsurf) .ne. 0 )
c    .     call core_error('erreur getviewsurface',*100)
       if ( nbcolo .ge. 256 ) then
          nbcolo = 256
       else if ( nbcolo .ge. 128 ) then
          nbcolo = 128
       else if ( nbcolo .ge. 64 ) then
          nbcolo = 64
       else if ( nbcolo .ge. 32 ) then
          nbcolo = 32
       else if ( nbcolo .ge. 16 ) then
          nbcolo = 16
       else if ( nbcolo .ge. 8 ) then
          nbcolo = 8
       else if ( nbcolo .ge. 4 ) then
          nbcolo = 4
       else
          nbcolo = 2
       endif
 9999  continue
c
c     nombre de couleurs de la table
c     ------------------------------
      vsurfname='/dev/fb'
      read (vsurfname,'(5a4)') (vsurf(i),i=1,5)
      if (nbcolo.gt.2) then
         vsurf(ddindex) = loc(cgpixwindd)
      else
         vsurf(ddindex) = loc(pixwindd)
      end if
      print *, 'nbcolo=', nbcolo
      vsurf(14) = nbcolo
c
c position initiale en forme normale et iconique (cf suncore rm b.4)
c     posit = '0,0,1100,800,4,4,64,64,0' // char(0)
      write (posit,1000) nint(xysun(15)), nint(xysun(16)),
     +   nint(xysun(5)), nint(xysun(6))
 1000 format (i6,',',i6,',',i6,',',i6,',4,4,64,64,0')
      posit(40:40) = char(0)
      pposit(1) = loc(posit)
      vsurf(21) = loc(pposit)
      if (initializevwsurf(vsurf, false) .ne. 0 )then
         if ( nbcolo .eq. 2)then
          call core_error('erreur initialisevwsurface',*100)
         else
            print *,' pb en couleur en test en b&w'
            nbcolo = 2
            goto 9999
         endif
      endif
      if (selectvwsurf(vsurf) .ne. 0 )
     .      call core_error('erreur selectvwsurface',*100)
c
c     === parametres de visualisation ===
c     === la verticale :
      dx = 0.
      dy = 1.
      call setviewup2(dx,dy)
c     === ndc coordonnees noirmalisees du device:
      call setndcspace2(xysun(13),xysun(14))
c    === dimension de la fenetre:
      call setwindow(0., xysun(9), 0., xysun(10))
c     === dimensions du viewport ===
      call setviewport2(0., xysun(13), 0., xysun(14))
c
      if (createtempseg() .ne. 0 )
     .      call core_error('erreur createtempseg',*100)
c === initialisation des devices d'entree ===
c     === bouttons de la souris ===
      call initializedevice(button, 1)
      call initializedevice(button, 2)
      call initializedevice(button, 3)
c     === localisateur su l'ecran ===
      call initializedevice(locator,1)
c     === entree d'une courbe ===
c
c === les echos ===
      call setecho(button,1,0)
      call setecho(button,2,0)
      call setecho(button,3,0)
      call setecho(locator,1,1)
c === surface d'echo ===
      call setechosurface(button, 1, vsurf)
      call setechosurface(button, 2, vsurf)
      call setechosurface(button, 3, vsurf)
      call setechosurface(locator, 1, vsurf)
c ====
      return
c     ===== erreur ===
 100  print*,'>> core_init'
      end
