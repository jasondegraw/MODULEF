      logical function inelm(p0,nue,nuf,dim
     +      ,coord,som,voi,typ,nbs,nbe)
      integer nue,nuf,nbs,nbe,dim
      real p0(dim)
      real coord(dim,nbs)
      integer som(4,nbe),voi(4,nbe),typ(nbe)
      include 'td2d.ins'
      external intri,volume
      logical intri
      real volume
c ======================================================================
      integer i,k,nbsom,nu,nuff
      real vv,vol,eps
      integer nusf(3,4) ! numero des 3 sommets d'une face 
      data nusf/4,3,2 ,1,3,4 ,4,2,1 ,1,2,3/
      data eps/4.e-4/

      nbsom=3
      nuf=4
      do nu=1,nbe
        goto(1,2,3,4,5),typ(nu)
1       continue
         call instxt(outfil,'INELM:ERREUR: Type inconnu')               #FR
c        call instxt(outfil,'INELM:ERROR: unknown type')                #GB
         call afftxt(outfil)
         print*,' INELM:ERREUR: Type inconnu=',typ(nu),' nue=',nu
         call dring
        goto 100

2       continue  ! segment 
        goto 100

3       continue  ! triangle 
        if(intri(coord(1,som(1,nu))
     +          ,coord(1,som(2,nu))
     +          ,coord(1,som(3,nu))
     +          ,p0,dim)
     +  )then
          inelm=.true.
          nue=nu
          return
        endif
        goto 100

4       continue    ! quadrangle
         print*,'QUADRANGLE INELM ',nu
        goto 1

5       continue    ! tetraedre
c       a t'il une face de peau?
c        do k=1,4
c          if(voi(k,nu).le.0)goto 50
c        enddo      
c        goto 100 ! pas interessant
c50      continue
        nuff=1
        vol=volume(coord(1,som(1,nu))
     +            ,coord(1,som(2,nu))
     +            ,coord(1,som(3,nu))
     +            ,coord(1,som(4,nu)) )
        do k=1,4   ! pour les 4 faces
          vv=volume(coord(1,som(nusf(1,k),nu))
     +             ,coord(1,som(nusf(2,k),nu))
     +             ,coord(1,som(nusf(3,k),nu))
     +             ,p0)
          if(vv.lt.-vol*eps)goto 100
          if(vv.le. vol*eps)then  ! volume nul on est sur une face
             nuff=k
          endif
        enddo
c        print*,' P0',p0,' dans tetraedre',nu,' nuff=',nuff
c       P0 est dans ou sur le tetraedre nu  sur sa face nuff
c        if(nuff.gt.0)then
          inelm=.true.
          nuf=nuff
          nue=nu
          return
c        endif
100     continue
      enddo
      inelm=.false.
      end
