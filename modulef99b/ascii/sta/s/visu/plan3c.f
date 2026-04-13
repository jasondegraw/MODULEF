      subroutine plan3c(res)
      integer res
c     calcul l'equation du plan de coupe a partir de 3 points donnes par leurs coordonnees
c     les coords des 3 points sont en bas de la pile
c    out: res=0 si on a rien fait
       include 'td2d.ins'
      external lgqnu
      real lgqnu
      external pticod
      integer pticod
c ======================================================================
      real v1(3),v2(3),vv(3),d
      integer i,l,status
      character*80 buf
         
c      print*,'plan3c',pskxyz,pstktx
      res=0
      if(fmark.le.0)then
        pskxyz=0
        pstktx=0 
        call instxt(outfil,
     +'ERREUR: PLAN3C: PAS DE FENETRE MARQUEE: ABANDON')                #FR
c    +'ERROR: PLAN3C: NO MARKED WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      pskxyz=pskxyz+1 ! on empile les coordonnees 
      do i=1,3    ! pour x y z 
        l=lstktx(i)
        if(l.gt.0)then
          status=0
          stkxyz(i,pskxyz)=lgqnu(stktxt(i)(1:l),status,outfil)
          if(status.ne.0)then
            call instxt(outfil,'ERREUR: PLAN3C: COORDONNEE ERRONEE: "'  #FR
c           call instxt(outfil,'ERROR: PLAN3C: WRONG COORDINATE: "'     #GB
     +           // stktxt(i)(1:l)//'"')
            call dring
            stkxyz(i,pskxyz)=0.
          endif
        else
          stkxyz(i,pskxyz)=0.
        endif
      enddo
      pstktx=0  ! remet la pile des  x y z a zero 
      if(pskxyz.eq.1)then  ! si pas 3 points on ne fait rien
        if(dimfen(fmark).eq.3)then
          call instxt(outfil,'Donnez le x,y,z du 2iem point')           #FR
c         call instxt(outfil,'Give the x,y,z of the 2iem point')        #GB
        else
          call instxt(outfil,'Donnez le x,y du 2iem point')             #FR
c         call instxt(outfil,'Give the x,y of the 2iem point')          #GB
        endif
        call afftxt(outfil)
        return
      else if(pskxyz.eq.2.and.dimfen(fmark).eq.3)then  ! si pas 3 points on ne fait rien
        call instxt(outfil,'Donnez le x,y,z du 3iem point')             #FR
c       call instxt(outfil,'Give the x,y,z of the 3iem point')          #GB
        call afftxt(outfil)
        return
      endif
      call bonoff(pticod(trois_coor),.false.)
      if(dimfen(fmark).eq.3)then
        do i=1,3
          v1(i)=stkxyz(i,2)-stkxyz(i,1)
          v2(i)=stkxyz(i,3)-stkxyz(i,1)
        enddo
        vv(1)=v1(2)*v2(3)-v2(2)*v1(3)
        vv(2)=v1(3)*v2(1)-v2(3)*v1(1)
        vv(3)=v1(1)*v2(2)-v2(1)*v1(2)
        d=sqrt(vv(1)**2+vv(2)**2+vv(3)**2)
        if(d.eq.0.)then
          call instxt(outfil,'ERREUR: PLAN3C: DETERMINANT NUL!')        #FR
c         call instxt(outfil,'ERROR: PLAN3C: NUL DETERMINANT!')         #GB
          write(buf,'(A,3(1P,G11.4))')'  xyz de p1=',(stkxyz(i,1),i=1,3)
          call instxt(outfil,buf)
          write(buf,'(a,3(1P,G11.4))')'  xyz de p2=',(stkxyz(i,2),i=1,3)
          call instxt(outfil,buf)
          write(buf,'(A,3(1P,G11.4))')'  xyz de p3=',(stkxyz(i,3),i=1,3)
          call instxt(outfil,buf)
          call dring
          v1(1)=0.
          v1(2)=0.
          v1(3)=1.
          d=1.
        endif
        planco(1,fmark)=vv(1)/d
        planco(2,fmark)=vv(2)/d
        planco(3,fmark)=vv(3)/d
        planco(4,fmark)=-(planco(1,fmark)*stkxyz(1,1)
     +                  +planco(2,fmark)*stkxyz(2,1)
     +                  +planco(3,fmark)*stkxyz(3,1))
      else ! equation de la droite 
        planco(1,fmark)=stkxyz(2,2)-stkxyz(2,1)
        planco(2,fmark)=-(stkxyz(1,2)-stkxyz(1,1))
        planco(3,fmark)=-( planco(1,fmark)*stkxyz(1,1)
     +                    +planco(2,fmark)*stkxyz(2,1) )
      endif

      pskxyz=0
      pstktx=0 
      call normpl(fmark) ! normalise l'equation du plan 
      call aff_equa(pticod(equa_plan))
      call aff_equa(outfil)
      res=1
      end
