      subroutine mshfr1 (c,nu,nbs,it1,ita,is1,s2,iop,err)
      integer nbs,c(2,nbs),nu(6,nbs+nbs-2),is1,s2,err,it1,ita,iop
      integer lstmx
      parameter (lstmx=256)
      integer lst(3,lstmx)
      integer s1,s3,x,y,det,nbac,t,ta
      integer l1,l2,la,p3(1:5)
      data p3 /2,3,1,2,3/

      t = it1
      s1 = nu(is1,t)
      x = c(1,s2)-c(1,s1)
      y = c(2,s2)-c(2,s1)
      nbac = 0
      l1 = is1
      l2 = p3(l1)
c      l3 = p3(l2)
      la = l2 + 3
c      print *,'  mshfr1 :',it1,is1,s1,s2
20    continue
      nbac = nbac + 1
      if(nbac.gt.lstmx) then
        print *,' fatal ERROR mshfr1 : lst trop petit ',nbac,lstmx
        err =8
        return
      endif
      lst(2,nbac) = t
      lst(3,nbac) = la
      if(iop.ge.70) call mshdrw (c,nu,6,t,iop)
      ta = nu(la,t)
      if(ta.le.0) then
        print *,' fatal ERROR mshfr1:la frontiere est croisee en ',t
        err =9
        return
      endif
      t  = ta/8
      la = ta-8*t
      s3 = nu(p3(la-2),t)
      if(s3.ne.s2) then
        det = x*(c(2,s3)-c(2,s1))-y*(c(1,s3)-c(1,s1))
c        print *,' s3 = ',s3,det
        if(det.gt.0) then
          la = 3+p3(la-3)
        elseif(det.lt.0) then
          la = 3+p3(la-2)
        else
          print *,' fatal ERROR mshfr1: le point ',s3
     +           ,' qui ne doit pas etre frontiere , l''est'
          err = 10
          return
        endif
        goto 20
      endif
c     c'est la que l'on peut construire la nouvelle frontiere
c     avec lst,nbac
      if(iop.ge.70) call mshdrw (c,nu,6,t,iop)
      call mshfr2 (c,nu,nbs,lst,nbac,it1,ita,s1,s2,iop,err)
      end
