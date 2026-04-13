      integer function mshlcl(c,nu,tete,s,nbs)
      integer nbs,c(2,nbs),nu(6,nbs+nbs-2),tete,s
      integer x,y,pt,ppt,det
      logical init

      x=c(1,s)
      y=c(2,s)
      init=.true.
      pt=tete
10    continue
      ppt=pt
      pt=nu(4,pt)
      if(pt.ne.tete) then
        det=x*c(2,nu(1,pt)) -y*c(1,nu(1,pt))
        if(det.lt.0) then
          init=.false.
          goto 10
        elseif(init.and.det.eq.0) then
          goto 10
        endif
      endif
      mshlcl=ppt
      end
