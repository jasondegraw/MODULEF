      subroutine mshfr2 (c,nu,nbs,lst,nbac,t,ta,ss1,ss2,iop,err)
      integer nbs,nbac,c(2,nbs),nu(6,nbs+nbs-2),lst(3,nbac)
      integer t,ta,ss1,ss2,iop,err
      integer ptlst,ttlst,pslst,pplst,s1,s2,s3,s4,x41,y41,x,y
      integer i,t1,a1,tt1,t2,a2,tt,i11,i12,i13,i21,i22,i23,aas,aa
      integer det1,det4,det2,det3
      integer mod3(3)
      integer vide
      parameter (vide=-2**30)
      data mod3/2,3,1/
      x = c(1,ss1)-c(1,ss2)
      y = c(2,ss1)-c(2,ss2)
      do 10 i=1,nbac-1
        lst(1,i)=i+1
10    continue
      lst(1,nbac)=0
      ttlst = 1
20    continue
      ptlst  = ttlst
      pplst  = 0
30    continue
      if(ptlst.gt.0) then
        t1=lst(2,ptlst)
        a1=lst(3,ptlst)
        tt1 = nu(a1,t1)
        t2 = tt1/(2**3)
        a2 = tt1-t2*(2**3)
        i11 =   a1 -3
        i12 =   mod3(i11)
        i13 =   mod3(i12)
        i21 =   a2 -3
        i22 =   mod3(i21)
        i23 =   mod3(i22)
        s1 = nu(i13,t1)
        s2 = nu(i11,t1)
        s3 = nu(i12,t1)
        s4 = nu(i23,t2)
        x41 = c(1,s4)-c(1,s1)
        y41 = c(2,s4)-c(2,s1)
        det2 = (c(1,s2)-c(1,s1))*y41-(c(2,s2)-c(2,s1))*x41
        det3 = (c(1,s3)-c(1,s1))*y41-(c(2,s3)-c(2,s1))*x41
        if(det2.gt.0.and.det3.lt.0) then
c         le quadrilataire est convexe on le retourne
c         update des sommets
c-------------------------
          nu(i12,t1) = s4
          nu(i22,t2) = s1
c         update du pointeur suivant
c-----------------------------------
          pslst=lst(1,ptlst)
          if(pslst.gt.0) then
            aas=lst(3,pslst)
            if(aas.eq.i22+3) then
              lst(2,pslst) = t1
              lst(3,pslst) = i11 + 3
            endif
          endif
c         update des aretes a1,a2
c-------------------------------
          tt1 = nu(i22+3,t2)
          nu(a1 ,t1) = tt1
          if(tt1.gt.0) then
            tt=tt1/(2**3)
            aa = tt1-(2**3)*tt
            nu(aa,tt)=  a1 +  (2**3) * t1
          elseif(tt1.ne.vide) then
            nu(2,-tt1)= a1 +  (2**3) * t1
          endif
          tt1 = nu(i12+3,t1)
          nu(a2 ,t2) = tt1
          if(tt1.gt.0) then
            tt=tt1/(2**3)
            aa=tt1-(2**3)*tt
            nu(aa,tt)= a2 +  (2**3) * t2
          elseif(tt1.ne.vide) then
            nu(2,-tt1)= a2 +  (2**3) * t2
          endif
          nu(i12+3,t1) =   i22+3 + (2**3)*t2
          nu(i22+3,t2) =   i12+3 + (2**3)*t1
          det1 = (c(1,s1)-c(1,ss1))*y-(c(2,s1)-c(2,ss1))*x
          det4 = (c(1,s4)-c(1,ss1))*y-(c(2,s4)-c(2,ss1))*x
          if(iop.ge.50) call mshdrw (c,nu,6,t1,iop)
          if(iop.ge.50) call mshdrw (c,nu,6,t2,iop)
          if(det1.lt.0.and.det4.gt.0) then
c           le sommets s4 est dans omega
            lst(2,ptlst) = t2
            lst(3,ptlst) = i22+3
          elseif(det1.gt.0.and.det4.lt.0) then
c           le sommets s1 est dans omega
            lst(2,ptlst) = t1
            lst(3,ptlst) = i12+3
          else
c           print *,'    on supprime l''arete dans  lst ',t1,a1,t2,a2
            if(pplst.eq.0) then
              ttlst = lst(1,ptlst)
              ptlst = ttlst
            else
              ptlst        = lst(1,ptlst)
              lst(1,pplst) = ptlst
            endif
            goto 30
          endif
        endif
        pplst = ptlst
        ptlst = lst(1,ptlst)
        goto 30
      endif
      if(ttlst.ne.0) goto 20
      nu(i12+3,t1) =  vide
      nu(i22+3,t2) =  vide
      t  = t2
      ta = t1
      do 40 i=1,nbac
       call mshopt (c,nu,lst(2,i),4,nbs,iop,err)
       call mshopt (c,nu,lst(2,i),5,nbs,iop,err)
       call mshopt (c,nu,lst(2,i),6,nbs,iop,err)
40    continue
      end
