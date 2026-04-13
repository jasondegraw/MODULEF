      subroutine aprxlcur4(p1,p2,p3,p4,p0,v1,v2,v3,v4,dim,out,sens,ptf
     +       ,coul,xyz,nbp,maxnbp,flec,longv)
      integer dim,out,ptf,coul
      real p1(dim),p2(dim),p3(dim),p4(dim),p0(dim)
      real v1(dim),v2(dim),v3(dim),v4(dim)
      real sens,longv
      integer nbp,maxnbp
      logical flec
      real xyz(3,maxnbp)   ! en 3d coordonnees des points generes
c     p1,p2,p3,p4 sommets du tetraedre
c     v1,v2,v3,v4 vecteurs aux sommets du tetraedre
c     p0 point de depart
c     en sortie:
c         p0
c         xyz, nbp  en 3d tableau des points de la ligne
      external intet,volume
      real volume
      logical  intet

      real v0(3),pt(3),v(3,4),mvmoy
      double precision b0(4,4),cb(4)
      real ptold(3),vit(3),diff(3),ptdraw(3)
      real perimetre,ldiff,mvit,coef
      real s1,s2,s3,s4
      integer k,l,nb,recur,modgraph,modflec,maxrecur
      logical in,in2
      parameter(maxrecur=12)
            
      modflec=maxnbp/6
c     coordonnees barycentrique de P0
      call cbary4(p1,p2,p3,p4,p0,cb)
      mvmoy=sqrt(v1(1)**2+v1(2)**2+v1(3)**2)
     +     +sqrt(v2(1)**2+v2(2)**2+v2(3)**2)
     +     +sqrt(v3(1)**2+v3(2)**2+v3(3)**2)
     +     +sqrt(v4(1)**2+v4(2)**2+v4(3)**2)
      mvmoy=mvmoy/4.
c     vitesse en p0
      do k=1,3
        v0(k)=sens*(v1(k)*cb(1)+v2(k)*cb(2)+v3(k)*cb(3)+v4(k)*cb(4))
      enddo      
      call cfbary4(p1,p2,p3,p4,b0)
      do k=1,3
        do l=1,4
          v(k,l)=b0(1,l)*v1(k)+b0(2,l)*v2(k)+b0(3,l)*v3(k)+b0(4,l)*v4(k)
        enddo
      enddo
c      print*,'V0=  ',v0
c      print*,'V(0)=',v(1,1)*p0(1)+v(1,2)*p0(2)+v(1,3)
c     +              ,v(2,1)*p0(1)+v(2,2)*p0(2)+v(2,3)
c      print*,'a1,b1,c1,d1=',v(1,1),v(1,2),v(1,3),v(1,4)
c      print*,'a2,b2,c2,d2=',v(2,1),v(2,2),v(2,3),v(2,4)
c      print*,'a3,b3,c3,d3=',v(3,1),v(3,2),v(3,3),v(3,4)
c      print*,'cb=',cb
      nb=0
      nbp=0
      modgraph=3   ! on trace une partie des points calcules
      nbp=nbp+1
      do k=1,3
        xyz(k,nbp)=p0(k)
      enddo
      perimetre=
     +      sqrt((p1(1)-p2(1))**2+(p1(2)-p2(2))**2+(p1(3)-p2(3))**2)
     +     +sqrt((p2(1)-p3(1))**2+(p2(2)-p3(2))**2+(p2(3)-p3(3))**2)
     +     +sqrt((p3(1)-p1(1))**2+(p3(2)-p1(2))**2+(p3(3)-p1(3))**2)
     +     +sqrt((p4(1)-p1(1))**2+(p4(2)-p1(2))**2+(p4(3)-p1(3))**2)
     +     +sqrt((p4(1)-p2(1))**2+(p4(2)-p2(2))**2+(p4(3)-p2(3))**2)
     +     +sqrt((p4(1)-p3(1))**2+(p4(2)-p3(2))**2+(p4(3)-p3(3))**2)
      do k=1,3
        pt(k)=p0(k)
        ptold(k)=p0(k)
        ptdraw(k)=p0(k)
        diff(k)=0.
      enddo
      in=.true.
      ldiff=perimetre
      mvit=perimetre
      longv=0.
      flec=.false.
     
1     continue
      in=intet(p1,p2,p3,p4,pt)
c     pt est-il a l'interieur du tetraedre ?
      if( longv.le.perimetre
     +.and.mvit.ge.mvmoy*1.e-6
     +.and.nbp. lt.maxnbp-1
     +.and.in
     +)then
        nb=nb+1
        do k=1,3
c         vitesse au point pt
          vit(k)=sens*(v(k,1)*pt(1)+v(k,2)*pt(2)+v(k,3)*pt(3)+v(k,4))
        enddo
        mvit=sqrt(vit(1)**2+vit(2)**2+vit(3)**2)
        if(mvit.ne.0.)then
          coef=perimetre/(maxnbp*mvit)
        else
          coef=1.
        endif
        do k=1,3
c         nouveau point pt
          pt(k)=pt(k)+vit(k)*coef  
          diff(k)=pt(k)-ptold(k)
        enddo
        ldiff=sqrt(diff(1)**2+diff(2)**2+diff(3)**2)
        longv=longv+ldiff
        if(mod(nb,modgraph).eq.0)then  ! trace un bout de ligne
c         on  repasse dans les coordonnees generales pour generer
          nbp=nbp+1      ! met les coordonnees en tableau
          do k=1,3
            xyz(k,nbp)=pt(k)
            ptdraw(k)=pt(k)
          enddo
        endif
        if(mod(nb,modflec).eq.0.and..not.flec)then   !  trace une fleche
          flec=.true. 
        endif
        do k=1,3
          ptold(k)=pt(k)
        enddo
        goto 1
      elseif(.not.in)then   ! on est dehors, on stop
        if(intet(p1,p2,p3,p4,ptold))then
c         calcul plus precis du point de sortie pt
c         intersection d'un des cotes du tetraedre avec le segment
c                   ( pt,ptold)
          do k=1,3
            vit(k)=(pt(k)-ptold(k))/2.
            pt(k)=ptold(k)+vit(k)
          enddo
          recur=0
200       continue
          in2=intet(p1,p2,p3,p4,pt)
          if(in2)then
            do k=1,3
              vit(k)=vit(k)/2.
              pt(k)=pt(k)+vit(k)
            enddo
          else
            do k=1,3
              vit(k)=vit(k)/2.
              pt(k)=pt(k)-vit(k)
            enddo
          endif
          recur=recur+1
          if(recur.le.maxrecur)then
            goto 200
          endif
          if(in2)then   ! on ne veut pas de point interieur
            do k=1,3
              pt(k)=pt(k)+2.*vit(k)
            enddo
          endif
        else
c          print*,' cas ptold etait dehors?'
        endif
      else
c        print*,' mvit=',mvit,' mvmoy=',mvmoy
c     +                    ,' perimetre=',perimetre
c        print*,'      longv=',longv
c        print*,'      nbp=',nbp,' maxnbp=',maxnbp
      endif

100   continue
      nbp=nbp+1         ! met les coordonnees en tableau
      do k=1,3
        xyz(k,nbp)=pt(k)
      enddo
c      print*,'perimetre=',perimetre,' |diff|=',ldiff,' longv=',longv
c     +      ,' nb=',nb,' coef=',coef,' nbp=',nbp
c     recherche de la face de sortie et du point de sortie
      do k=1,3
        p0(k)=pt(k)    
      enddo
      if(in)then
        out=0
      else
c       recherche de la face par laquelle on est sortie        
        s1=volume(p0,p2,p3,p4)
        s2=volume(p1,p0,p3,p4)
        s3=volume(p1,p2,p0,p4)
        s4=volume(p1,p2,p3,p0)
        out=1
        if(s2.lt.s1)then
          out=2
          s1=s2
        endif
        if(s3.lt.s1)then
          out=3
          s1=s3
        endif
        if(s4.lt.s1)out=4
      endif
      end

