      subroutine msha1p (t,s,c,nu,reft,tete,nbt,nbs,iop,err)
      integer t,s,nbt,nbs,tete,iop,err
      integer c(2,nbs),nu(6,2*(nbs-1)),reft(2*(nbs-1))
      integer t1,t2,t3,ta2,ta3,ia2,ia3,tta,i

      t1 = t
      if(mod(iop,10).ge.9) then
        print *,' t old',t,(nu(i,t1),i=1,6)
      endif
      if(tete.eq.0) then
       nbt= nbt+1
       t2=nbt
      else
       t2=tete
       tete=nu(1,tete)
      endif
      if(tete.eq.0) then
       nbt= nbt+1
       t3=nbt
      else
       t3=tete
       tete=nu(1,tete)
      endif
      nu(1,t2) = s
      nu(2,t2) = nu(2,t)
      nu(3,t2) = nu(3,t)
      nu(4,t2) = 5 + (2**3)*t1
      nu(5,t2) = nu(5,t)
      nu(6,t2) = 5 + (2**3)*t3
 
      nu(1,t3) = nu(1,t)
      nu(2,t3) = s
      nu(3,t3) = nu(3,t)
      nu(4,t3) = 6 + (2**3)*t1
      nu(5,t3) = 6 + (2**3)*t2
      nu(6,t3) = nu(6,t)
 
      tta = nu(5,t)
      if(tta.gt.0) then
       ta2 = tta/(2**3)
       ia2 = tta - (2**3)*ta2
       nu(ia2,ta2) = 5 + (2**3)*t2
       if(mod(iop,10).ge.9)print *,' ta2 ',ta2,ia2,(nu(i,ta2),i=1,6)
      endif
      tta = nu(6,t)
      if(tta.gt.0) then
       ta3 = tta/(2**3)
       ia3 = tta - (2**3)*ta3
       nu(ia3,ta3) = 6 + (2**3)*t3
       if(mod(iop,10).ge.9)print *,' ta3 ',ta3,ia3,(nu(i,ta3),i=1,6)
      endif
 
      nu(3,t1) = s
      nu(5,t1) = 4 + (2**3)*t2
      nu(6,t1) = 4 + (2**3)*t3
 
      reft(t2) = reft(t)
      reft(t3) = reft(t)
 
      if(iop.ge.50) call mshdrw (c,nu,6,t1,iop)
      if(iop.ge.50) call mshdrw (c,nu,6,t2,iop)
      if(iop.ge.50) call mshdrw (c,nu,6,t3,iop)
      if(mod(iop,10).ge.9) then
        print *,' t1 ',t1,(nu(i,t1),i=1,6)
        print *,' t2 ',t2,(nu(i,t2),i=1,6)
        print *,' t3 ',t3,(nu(i,t3),i=1,6)
      endif
      call mshopt (c,nu,t1,4,nbs,iop,err)
      if(err.ne.0) return
      call mshopt (c,nu,t2,5,nbs,iop,err)
      if(err.ne.0) return
      call mshopt (c,nu,t3,6,nbs,iop,err)
      if(err.ne.0) return
      end
