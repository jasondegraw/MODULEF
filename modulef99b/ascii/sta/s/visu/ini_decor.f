      subroutine ini_decor
      include 'td2d.ins'
      external pticod 
      integer pticod 
c ======================================================================
      integer coltxt,colfnd,i
                             
      call commen('INI_DECOR')
c      print*,'ini_decor'
      call colbut(ptecran,colfnd,coltxt)
      ptbcom=0
      pstktx=0
      cpxy=0
      chxcom=ctext ! choix initial TEXTE 
      typcom=continue
      thicom=0.1
      sizcom=0.5
      angcom=0.
      ctxcom=0.
      ctycom=0.
      coucom(1)=1.
      coucom(2)=0.
      coucom(3)=0.
      do i=1,3   ! extrema graduations
        grdcom(1,i)=1.
        grdcom(2,i)=0.
      enddo
      tyccom(0)=0  ! coord en % fenetre
      tyccom(1)=0  ! coord en % fenetre
      call setitm(pticod(c_typ_coord),'Coord %\\Fenetre')
      call bonoff(pticod(c_bouger),.false.)
      call bonoff(pticod(c_modifier),.false.)
      call bonoff(pticod(c_creer),.false.)
      call bonoff(pticod(c_detruire),.false.)
      call bonoff(pticod(c_couleur),.false.)

      call valcur(pticod(c_taille),sizcom)
      call valcur(pticod(c_thick),thicom)
      call valcur(pticod(c_angle),angcom)
      call valcur(pticod(c_centrage_x),ctxcom)
      call valcur(pticod(c_centrage_y),ctycom)
      call ini_decor1
      call ini_decor2
      end

