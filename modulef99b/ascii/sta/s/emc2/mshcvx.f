      subroutine mshcvx(direct,c,nu,pfold,nbs,iop,err)
      integer nbs,c(2,nbs),nu(6,nbs+nbs-2),pfold,iop,err
      logical direct
      integer pp,ps,i1,i2,i3,i4,i5,i6
      integer pf,psf,ppf,s1,s2,s3,t,t4,t5,a4,a5,det,tt4,tt5
      if(direct) then
        pp=3
        ps=4
        i1=1
        i2=3
        i3=2
        i4=6
        i5=5
        i6=4
      else
        pp=4
        ps=3
        i1=1
        i2=2
        i3=3
        i4=4
        i5=5
        i6=6
      endif
10    continue
      ppf=pfold
      pf =nu(ps,pfold)
      psf=nu(ps,pf)
      s1=nu(1,ppf)
      s2=nu(1,pf)
      s3=nu(1,psf)
      det =   ( c(1,s2) - c(1,s1) ) * ( c(2,s3) - c(2,s1) )
     +      - ( c(2,s2) - c(2,s1) ) * ( c(1,s3) - c(1,s1) )
c      print *,' mshcvx convexification de ', s1,s2,s3,det,direct
      if(((.not.direct).and.det.gt.0).or.(direct.and.det.lt.0)) then
c       on ajoute un triangle t et on detruit une arete
c       -----------------------------------------------
        if(direct) then
         tt4 = nu(2,ppf)
         tt5 = nu(2,pf)
        else
         tt4 = nu(2,pf)
         tt5 = nu(2,psf)
        endif
        t4 = tt4/(2**3)
        t5 = tt5/(2**3)
        a4 = tt4 -8 * t4
        a5 = tt5 -8 * t5
c       destruction de l'arete frontiere en pf
c       --------------------------------------
        nu(ps,ppf) = psf
        nu(pp,psf) = ppf
c       on remplace l'arete frontiere par l'element genere
c       ---------------------------------------------------
        t = pf
c       update de l'arete non detruite
c       ------------------------------
        if(direct) then
          nu(2,ppf) = (2**3) * t + i6
        else
          nu(2,psf) = (2**3) * t + i6
        endif
c       on cree l'element
c       -----------------
        nu(i1,t ) = s1
        nu(i2,t ) = s2
        nu(i3,t ) = s3
        nu(i4,t ) = (2**3) * t4 + a4
        nu(i5,t ) = (2**3) * t5 + a5
        if(direct) then
          nu(i6,t ) = -ppf
        else
          nu(i6,t ) = -psf
        endif
        nu(a4,t4) = (2**3) * t + i4
        nu(a5,t5) = (2**3) * t + i5
        if(iop.ge.50) call mshdrw (c,nu,6,t,iop)
        call mshopt (c,nu,t5,a5,nbs,iop,err)
        if(err.ne.0) return
        goto 10
      endif
      end
