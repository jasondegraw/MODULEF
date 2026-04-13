      real function qualite_tet(sa,xyz,nbs)
      integer sa(4),nbs
      real xyz(3,nbs)
c     renvoie le criter a maximiser pour optim_s  ( 0 ... 1)
c     l'optimum pour ce criter doit etre sa valeur maximum
c     car on cherche a faire la max(min(criter))
c     sa(4) = liste des sommets du tetraedre 
      external volume4,surface
      real volume4,surface
c-----------------------------------------------------------------------
      integer j,k,s1,s2,f
      real vol,xyzs(3,4),rap,surf,surfi(4)
      real infini
      parameter(infini=1.e+30)
      integer nusa(2,6) ! numero des 2 sommets de l'arete
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      data nusa/1,2 ,1,3 ,1,4 ,2,3 ,2,4 ,3,4/
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
           
      qualite_tet=infini
      do k=1,3
        do j=1,4
          xyzs(k,j)=xyz(k,sa(j))
        enddo
      enddo
      rap=0.
      do j=1,6  ! calcul du plus long cote 
        s1=nusa(1,j)
        s2=nusa(2,j)
        rap=max(rap,sqrt( (xyzs(1,s1)-xyzs(1,s2))**2
     $                   +(xyzs(2,s1)-xyzs(2,s2))**2
     $                   +(xyzs(3,s1)-xyzs(3,s2))**2 ) )
      enddo
c     rayon sphere inscrite / le plus grand cote
      vol=volume4(sa,xyz,nbs)
      if(vol.le.0.)then
        rap=vol
        print*,'Qualite_tet tetra',sa,' vol=',vol
      else
        surf=0.
        do f=1,4     ! pour les 4 faces
          surfi(f)=surface(xyzs(1,nusf(1,f))
     +                    ,xyzs(1,nusf(2,f))
     +                    ,xyzs(1,nusf(3,f)),3)
          surf=surf+surfi(f)
        enddo  
        rap=(3.*vol)/(surf*rap)
      endif
c     on normalise qualite_tet entre 0 et 1
      qualite_tet=rap*sqrt(24.)
      end
