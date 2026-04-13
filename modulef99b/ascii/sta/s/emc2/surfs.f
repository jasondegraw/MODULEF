      real function surfs(x1,y1,x2,y2)
      real x1,y1,x2,y2
c
c     renvoie la valeur de la surface en dessous du segment
c
      surfs=(y1+y2)*(x1-x2)/2.
      return
      end
