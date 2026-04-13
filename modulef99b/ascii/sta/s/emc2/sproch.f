      integer function sproch(xx,yy)
      include 'emc2_commons.ins'
      integer i,tproch
      real dist,disti,xx,yy
      adrtri = tproch(xx,yy)
      if(adrtri.eq.0) then
        sproch = 0
      else
        i = nsea(1,adrtri)
        sproch = i
        dist = (cr(1,i)-xx)**2+(cr(2,i)-yy)**2
        i = nsea(2,adrtri)
        disti = (cr(1,i)-xx)**2+(cr(2,i)-yy)**2
        if(disti.lt.dist) then
          sproch= i
          dist = disti
        endif
        i = nsea(3,adrtri)
        disti = (cr(1,i)-xx)**2+(cr(2,i)-yy)**2
        if(disti.lt.dist) then
          sproch= i
cx          dist = disti
        endif
      endif
      end
