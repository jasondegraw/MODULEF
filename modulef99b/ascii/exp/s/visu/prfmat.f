      subroutine prfmat(mat,dim,outfil)
      integer dim,outfil
      real mat(dim,dim)
        
      integer i,j,k,l,ires,lbuf
      real xv1,yv1,valp(3),vctp(3,3),t(6),vp(2)
      double precision valpd(3),vctpd(3,3),td(6)
      character*256 buf

      integer longg
      external longg
      

      do i=1,dim
        if(dim.eq.2)then
          write(buf,2) (mat(i,j),j=1,dim)
        else
          write(buf,3) (mat(i,j),j=1,dim)
        endif
        call instxt(outfil,buf)
        lbuf=longg(buf)
        print*,buf(1:lbuf)
      enddo
c     valeurs et vecteurs propres

      if(dim.eq.2)then
        t(1)=mat(1,1)
        t(2)=mat(2,1)
        t(3)=mat(2,2)
        t(4)=mat(1,2)
        call vpm2dr(t,vp(1),vp(2),xv1,yv1,ires)
        if(ires.ne.0)goto 1
        if(abs(vp(1)).ge.abs(vp(2)))then   !  xv1,yv1 associe a valp(1)
          valp(1)=vp(1)
          vctp(1,1)=xv1
          vctp(2,1)=yv1
          valp(2)=vp(2)
          vctp(1,2)=-yv1
          vctp(2,2)= xv1
        else                       ! xv1,yv1 associe a valp(2)
          valp(1)=vp(2)
          vctp(1,1)=xv1
          vctp(2,1)=yv1
          valp(2)=vp(1)
          vctp(1,2)=-yv1
          vctp(2,2)= xv1
        endif
      else
        l=7
        do j=3,1,-1
          do k=j,1,-1
            l=l-1
            td(l)=mat(k,j)
          enddo
        enddo
        call vam3dd(td,valpd,ires)
        if(ires.ne.0)goto 1
        call vpm3dd(td,valpd,vctpd,ires)
        if(ires.ne.0)goto 1
        do j=1,3
          valp(j)=valpd(j)
          do k=1,3
            vctp(k,j)=vctpd(k,j)
          enddo
        enddo
      endif
      buf='  Valeurs propres'                                           #FR
c     buf='  Eigen values'                                              #GB
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)
      if(dim.eq.2)then
        write(buf,2)(valp(k),k=1,dim)
      else
        write(buf,3)(valp(k),k=1,dim)
      endif
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)
      buf='  Vecteurs propres'                                          #FR
c     buf='  Eigen vector'                                              #GB
      call instxt(outfil,buf)
      lbuf=longg(buf)
      print*,buf(1:lbuf)
      do i=1,dim
        if(dim.eq.2)then
          write(buf,2)(vctp(k,i),k=1,dim)
        else
          write(buf,3)(vctp(k,i),k=1,dim)
        endif
        call instxt(outfil,buf)
        lbuf=longg(buf)
        print*,buf(1:lbuf)
      enddo
1     continue
2     format('    ','[',g14.7,',',g14.7,']')
3     format('    ','[',g14.7,',',g14.7,',',g14.7,']')
      end
