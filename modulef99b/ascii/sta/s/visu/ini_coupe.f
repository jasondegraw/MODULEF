      subroutine ini_coupe
       include 'td2d.ins'
       external pticod
       integer pticod
c ======================================================================
      character*64 nommn(8)
      integer lmn(8),n

      call commen('INI_COUPE')
c      print*,'ini_coupe'
      pskxyz=0   ! init pointeur pile des xyz 
      pstktx=0
      if(fmark.le.0)then
        call setitm(pticod(aff_coupe),'Coupe opaque')
        return
      endif
      if(modcut(fmark).eq.opaque_cut)then
        call setitm(pticod(aff_coupe),'Coupe opaque')
        call bactiv(pticod(gen_section),.false.)
      elseif(modcut(fmark).eq.transpar_cut)then
        call setitm(pticod(aff_coupe),'Coupe transparente')
        call bactiv(pticod(gen_section),.false.)
      elseif(modcut(fmark).eq.section_cut)then
        call setitm(pticod(aff_coupe),'Section')
      endif
      if(itrsdb(1,fmark).ne.isovaleurs.and.dimfen(fmark).eq.2)then
        call bactiv(pticod(gen_section),.false.)
        call instxt(outfil,
     + 'WARNING: En 2D, il faut des isovaleurs pour generer la section')#FR
c    + 'WARNING: In 2D, we need isovalues in order to generate section')#GB
        call afftxt(outfil)
        call dring
      else
        call bactiv(pticod(gen_section),.true.)
      endif
      if(dimfen(fmark).eq.3)then
        call setitm(pticod(equa_plan_coupe),'Equation plan de coupe')
        call setitm(pticod(trois_points),'Coupe 3 points')
        call setitm(pticod(trois_points_proche)
     +                      ,'Coupe 3 points du maillage')
        call setitm(pticod(trois_coor),'3 coordonnees')
      elseif(dimfen(fmark).eq.2)then
        call setitm(pticod(equa_plan_coupe),'Equation droite de coupe')
        call setitm(pticod(trois_points),'Coupe 2 points')
        call setitm(pticod(trois_points_proche)
     +                      ,'Coupe 2 points du maillage')
        call setitm(pticod(trois_coor),'2 coordonnees')
      endif
      call bonoff(pticod(trois_points),.false.)
      call bonoff(pticod(trois_points_proche),.false.)
      call bonoff(pticod(equa_plan_coupe),.false.)
      call bonoff(pticod(trois_coor),.false.)
      n=8
      call inqstk('fmenus',nommn,lmn,n)
      if(nommn(n)(1:lmn(n)).ne.'def_coupe')then 
        return
      endif
      call aff_equa(pticod(equa_plan))
      end
