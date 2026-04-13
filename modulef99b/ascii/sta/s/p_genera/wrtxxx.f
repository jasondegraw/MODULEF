      subroutine wrtxxx(posx,ycm,bas,haut,chfr,nucari,buf,i1,i2,nbcmax,
     +                    shift)
      real  posx(0:255),ycm,bas,haut,chfr
      integer i1,i2,nbcmax,nucari,shift
      character*255 buf
c       shift = decalage du texte dans la fenetre >= 0 
c=================================================================================
      integer i
       
      if(nucari-shift.le.nbcmax)then
        call marqtx(posx(nucari-shift),ycm,bas,haut,chfr)  ! trace la marque 
      endif
      do i=i1,i2                            ! affiche buf 
        if(i.gt.shift.and.i-shift.lt.nbcmax)then
          call txtsrn(buf(i:i) // ' ',2,posx(i-shift),ycm)
        endif
      enddo      
      end
