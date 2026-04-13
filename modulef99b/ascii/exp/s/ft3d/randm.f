      real function randm(seed)
      integer seed
c     si seed <0 init sinon renvoie un nombre entre 0 et 1.
c     fonctionement garanti que pour les machines ayant des entiers
c       de 32 bits
      integer prec
      parameter(prec=64)
      double precision dm,grand,rdm(0:prec)
      integer k
      save grand,rdm,k
      integer iinfo
      external iinfo

      if(seed.lt.0 .or. k.eq.-1)then
c       initialisation
        grand=iinfo('GRAND')
        do k=0,prec
          rdm(k)= 2.d0*k**3 + 1.d0
        enddo
        rdm(0)=abs(seed)
        do k=1,prec
c         initialisation de rdm par des nombres impaires
          rdm(k)=mod(2.d0*rdm(k-1)+1.d0,grand)
 2        if(mod(rdm(k),2.d0).eq.0)then
            rdm(k)=mod(rdm(k)+rdm(mod(k+prec-22,prec)),grand)
            goto 2
          endif
        enddo
        k=55
      endif
c     x(n)= x(n-24) * x(n-55)   [mod 2**32]
      dm=mod(rdm(mod(k+prec-24,prec)) * rdm(mod(k+prec-55,prec)),grand)
 1    if(dm.eq.0.d0)then
        dm=mod(3.d0*rdm(mod(k+31,prec))/2.d0+1.d0,grand)
        goto 1
      endif
      rdm(k)=dm
      k=mod(k+1,prec)
      randm=dm/grand  ! pour mettre entre 0 et 1.
      end

