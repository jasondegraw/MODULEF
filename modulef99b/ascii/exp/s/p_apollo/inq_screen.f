      subroutine inq_screen (size,hplane)
      integer ist
      integer*2 size(2),hplane,i
      integer maxscrn
      parameter(maxscrn=15)
      integer*2 size_screen (3,0:maxscrn)
      data size_screen     /
     +     800  , 1024 , 1
     +   , 1024 , 800  , 1
     +   , 1024 , 1024 , 4
     +   , 1024 , 1024 , 8
     +   , 1024 , 800  , 4
     +   , 1024 , 800  , 8
     +   , 1280 , 1024 , 8
     +   , 1024 , 800  , 8
     +   , 1024 , 800  , 4
     +   , 1280 , 1024 , 1
     +   , 1024 , 800  , 8
     +   , 1024 , 800  , 1
     +   , 1280 , 1024 , 8
     +   , 1280 , 1024 , 8
     +   , 1280 , 1024 , 8
     +   , 1280 , 1024 , 1
     +   /
      hplane = 0
      size(1)=800
      size(2)=800
      call gpr_$inq_config(i,ist)
c      print*,'INQ_SCREEN: INQ_CONFIG RETOURNE:',i
      if(ist.ne.0) then
       call print_error('inq_screen',ist)
       call tilt
      else
       if(i.ge.0.and.i.le.maxscrn) then
         size(1) = size_screen (1,i)
         size(2) = size_screen (2,i)
         hplane  = size_screen (3,i) -1
       else
         print *,'erreur inq_screen ecran inconnue ',i
         call tilt
       endif
      endif
      end
 
