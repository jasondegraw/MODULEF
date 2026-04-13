      subroutine txtbut(ptbut,itm,litm,xmin,xmax,ymin,ymax)
      integer ptbut,litm
      character*(*) itm
      real xmin,xmax,ymin,ymax
c     affichage du texte du bouton d'extremas xmin,xmax,ymin,ymax
c     en in:
c       ptbut = pointeur sur bouton
c       itm   = texte a affiche de litm caracteres
c       xmin,xmax,ymin,ymax = extremas du bouton
       include 'boutons.ins'
c ======================================================================
      integer i,j,k,nl
      real dy,h,posx,posy

c     affichage du texte de la touche
      call ctrtxt(0.5,0.5)
      h=siztxt(ptbut)
      nl=nbline(ptbut)
      if(nl.gt.1)then
        dy=(ymax-ymin)/(nl+1)
        posy=ymax                            ! centrage en y 
      else
        dy=ymax-ymin
cccc        posy=(ymax+ymin)/2.+dy+0.1   ! centrage en y 
        posy=(ymax+ymin)/2. +dy    ! ajoute dy car il sera retirer a l'affichage
      endif
         
      call drw3tx(h,0.,0)

      i=0
      k=1
      nl=1
      j=0
      posx=(xmin+xmax)/2.  ! centrage en x 
2     continue
      i=i+1
      if(i.le.litm)then
        if(itm(i:i).eq.'\\')then
          if(i+1.le.litm)then
            if(itm(i+1:i+1).ne.'\\')then
c             new_line
              if(i-k.gt.0.and.i-1.ne.0)then
                call tttbut(itm(k:i-1),i-k-j,posx,posy-dy*nl)
              endif
              nl=nl+1
              j=0
              k=i+1
            elseif(itm(i+1:i+1).eq.'\\')then
             j=j+1
             i=i+1
            endif
          else
c           new_line
            if(i-k.gt.0.and.i-1.ne.0)then
              call tttbut(itm(k:i-1),i-k-j,posx,posy-dy*nl)
            endif
            nl=nl+1
            j=0
            k=i+1
          endif
        endif
        goto 2
      endif
      i=i-1
      if(i-k+1.gt.0)then
        call tttbut(itm(k:i),i-k+1-j,posx,posy-dy*nl)
      endif
      call ctrtxt(0.,0.)
      call thick(mince)
      end
