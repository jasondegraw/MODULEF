      integer function aproch(xx,yy)
      include 'emc2_commons.ins'
      external tproch
      integer i,j,tproch,p3(3)
      real dist,disti,xx,yy
      data p3/2,3,1/
      adrtri = tproch(xx,yy)
      if(adrtri.eq.0) then
        aproch = 0
      else
        i = nsea(1,adrtri)
        j = nsea(2,adrtri)
        aproch = 4
        dist = aireta(1)**2/((cr(1,i)-cr(1,j))**2+(cr(2,i)-cr(2,j))**2)
        i = j
        j = nsea(3,adrtri)
        disti = aireta(2)**2/((cr(1,i)-cr(1,j))**2+(cr(2,i)-cr(2,j))**2)
        if(disti.lt.dist) then
          aproch = 5
          dist = disti
        endif
        i = j
        j = nsea(1,adrtri)
        disti = aireta(3)**2/((cr(1,i)-cr(1,j))**2+(cr(2,i)-cr(2,j))**2)
        if(disti.lt.dist) then
          aproch = 6
        endif
      endif
      end
