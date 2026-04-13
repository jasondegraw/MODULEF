      subroutine ini_visu3d(i)
      integer i
c    init des curseur et autres boutons variables pour la fenetre marquee
c    si i!= 0 on fait setvisu3d
      include 'td2d.ins'
      integer pticod
      external pticod
c ======================================================================
      integer j

c      print*,'INI VISU3D'
      ptlat=pticod(latitude)
      ptlon=pticod(longitude)
      ptdis=pticod(dobs)
      ptouv=pticod(ouverture)
      ptvert=pticod(verticale)
      ptobsx=pticod(obsx)
      ptobsy=pticod(obsy)
      ptobsz=pticod(obsz)
      ptpvux=pticod(pvux)
      ptpvuy=pticod(pvuy)
      ptpvuz=pticod(pvuz)
      ptauto=pticod(auto)
      if(fmark.gt.0)then
        if(i.eq.0)then
          do j=1,4
            masque(j,fmark)=f(j,fmark)
          enddo
        endif
        if(alpha(fmark).eq.0.)then
          call nopers(.true.)
          call auto_fmark(2)
        else
          call nopers(.false.)
        endif
      endif
      if(i.ne.0)call setvisu3d
      end
