      subroutine effac4(x,y,dx,dy)
      real x,y,dx,dy
      real r,v,b
      call inqcol(r,v,b)
      call ligh3(-1,-1,0)
      call debfac(0)
         call linsrn(x,y,x+dx,y)
         call linsrn(x+dx,y,x+dx,y+dy)
         call linsrn(x+dx,y+dy,x,y+dy)
         call linsrn(x,y+dy,x,y)
      call finfac
      call setcol(r,v,b)
      end
