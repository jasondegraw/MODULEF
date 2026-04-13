       real function atang2(y,x)
       real x,y
       if(x.eq.0..and.y.eq.0.)then
         atang2=0.
       else
         atang2=atan2(y,x)
       endif
       return
       end
