      real function qualite_tri(t3,xyz,nbs,dim)
c     mesure la qualite d'un triangle t3
      integer dim,t3(4),nbs
      real xyz(dim,nbs)
c-------------------------------------------------------------------
      external surface
      real surface
      real ri,rc,p,s,xyzp(3,3),cote(3)
      integer j,k
      integer next3(0:4)
      data next3/1,2,3,1,2/
             
      do j=1,3
        do k=1,dim
          xyzp(k,j)=xyz(k,t3(j))
        enddo
      enddo
      do j=1,3
        cote(j)=0.
        do k=1,dim
          cote(j)=cote(j)+(xyzp(k,j)-xyzp(k,next3(j)))**2
        enddo
        cote(j)=sqrt(cote(j))
      enddo
      p=0.5*(cote(1)+cote(2)+cote(3))     ! demi perimetre 
      s=surface(xyzp(1,1),xyzp(1,2),xyzp(1,3),dim)
      if(s.eq.0.)then
        qualite_tri=0.
      else
        ri=s/p                                ! rayon cercle inscrit 
        rc=max(cote(1),cote(2),cote(3))
        qualite_tri=(sqrt(3.)*rc/ri)/6.
      endif
      end
