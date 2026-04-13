      subroutine  bs1(buf,nucari,nbc,posx,ycm,colfnd,coltxt
     +      ,bas,haut,chfr,nbcmax,shift)
      character*255 buf
      integer nucari,nbc,colfnd,coltxt,nbcmax,shift
      real posx(0:255),ycm,bas,haut,chfr
c     traitement d'un back-space, on edite buf et on l'affiche ainsi que le curseur
c     en in:
c        buf  = buffer a editer
c       nucari= position du curseur
c        nbc  = nombre  total de caracters de buf
c       posx  = tableau des positions en X des caracteres de buf
c       ycm   = position en Y du texte
c       colfnd,coltxt = couleurs du inpad
c       bas   = valeur relative en cm. de la position du bas du curseur
c       haut   = valeur relative en cm. de la position du haut du curseur
c       chfr   = valeur relative en cm. du chanfrein du curseur
c       shift  = decalage du texte dans la fenetre >= 0 
c     en out:
c        buf  = buffer a editer
c       nucari= position du curseur
c        nbc  = nombre  total de caracters de buf
c ======================================================================
      integer i

      if(nucari-shift.gt.1)then      
c       effacement de ce qui suit nucari
        call ligh3(-1,-1,colfnd)                 ! effacement 
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)  ! trace la marque 
        nucari=nucari-1
        call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc,nbcmax,
     +              shift)
        nbc=nbc-1
        do i=nucari,nbc
          buf(i:i)=buf(i+1:i+1)   ! decalage de 1 caractere 
        enddo 
        call ligh3(-1,-1,coltxt)    ! reaffichage 
        call wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,nucari,nbc,nbcmax,
     +             shift)
      endif
      if(nbc.eq.0)nucari=1
      end
