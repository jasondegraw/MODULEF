      subroutine plan3p(res)
      integer res
c     calcul l'equation du plan de coupe a partir de 3 points
c      en 3D: les coords des 3 points sont en haut de la pile
c     out: res=0 si on a rien fait
       include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================
      real v1(3),v2(3),vv(3),d
      integer i,k
      character*80 buf
         
c      print*,'plan3p',pskxyz
      res=0
      if(fmark.le.0)then
        pskxyz=0
        call instxt(outfil,
     +'ERREUR: PLAN3P: PAS DE FENETRE MARQUEE: ABANDON')                #FR
c    +'ERROR: PLAN3P: NO MARKED WINDOW: WE LEAVE')                      #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(dimfen(fmark).eq.3)then
        if(pskxyz.lt.6)return ! on n'a pas encore tout fait 
        call bonoff(pticod(trois_points),.false.)
        call bonoff(pticod(trois_points_proche),.false.)
        if(text(1:3).ne.'OOO')then
          call instxt(outfil
     +            ,'WARNING:UN POINT N''EST PAS DESIGNABLE')            #FR
c    +            ,'WARNING:A POINT IS NOT PICKABLE')                   #GB
          call afftxt(outfil)
          call dring
          return
        endif
        do k=1,3
          v1(k)=stkxyz(k,mxsktx-1)-stkxyz(k,mxsktx)
          v2(k)=stkxyz(k,mxsktx-2)-stkxyz(k,mxsktx)
        enddo
        vv(1)=v1(2)*v2(3)-v2(2)*v1(3)
        vv(2)=v1(3)*v2(1)-v2(3)*v1(1)
        vv(3)=v1(1)*v2(2)-v2(1)*v1(2)
        d=sqrt(vv(1)**2+vv(2)**2+vv(3)**2)
        if(d.eq.0.)then
          call instxt(outfil,'ERREUR: PLAN3P: DETERMINANT NUL!')        #FR
c         call instxt(outfil,'ERROR: PLAN3P: NUL DISCRIMINANT!')        #GB
          write(buf,'(A,3(1P,G11.4))')'    xyz de p1='
     +                                       ,(stkxyz(i,mxsktx),i=1,3)
          call instxt(outfil,buf)
          write(buf,'(A,3(1P,G11.4))')'    xyz de p2='
     +                                       ,(stkxyz(i,mxsktx-1),i=1,3)
          call instxt(outfil,buf)
          write(buf,'(A,3(1P,G11.4))')'    xyz de p3='
     +                                       ,(stkxyz(i,mxsktx-2),i=1,3)
          call instxt(outfil,buf)
          call dring
          v1(1)=0.
          v1(2)=0.
          v1(3)=1.
          d=1.
        endif
        planco(4,fmark)=0.
        do k=1,3
          planco(k,fmark)=vv(k)/d
          planco(4,fmark)=planco(4,fmark)
     +                   -planco(k,fmark)*stkxyz(k,mxsktx)
        enddo
      else ! equation de la droite 
        if(pskxyz.lt.2)return ! on n'a pas encore tout fait 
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
