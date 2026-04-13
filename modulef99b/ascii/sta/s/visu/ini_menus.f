      subroutine ini_menus
       include 'td2d.ins'
c ======================================================================
      character*64 nommn(8)
      integer lmn(8),n,i
        
c      print*,'ini_menus'
c       call commen('INI_MENUS')
      n=8
      call inqstk('fmenus',nommn,lmn,n)
c      print*,'ini_menus:',n
c      do i=n,1,-1
c        print*,'    ',i,'  "',nommn(i)(1:lmn(i)),'"'
c      enddo
      if(n.gt.0)then
        if(nommn(n)(1:lmn(n)).eq.'comment_voir')then
          call ini_com_voir  ! mise a jour eventuelle 
        elseif(nommn(n)(1:lmn(n)).eq.'isovaleurs')then
          call ini_isoval  ! mise a jour eventuelle 
        elseif(nommn(n)(1:lmn(n)).eq.'visu3d')then
          call ini_visu3d(1)  ! mise a jour eventuelle des curseurs
        elseif(nommn(n)(1:lmn(n)).eq.'lecture')then
          call ini_lecture ! mise a jour eventuelle des outxt de lecture
        elseif(nommn(n)(1:lmn(n)).eq.'def_coupe')then
          call ini_coupe
        elseif(nommn(n)(1:lmn(n)).eq.'deformees')then
          call ini_deforme
        elseif(nommn(n)(1:lmn(n)).eq.'vecteur')then
          call ini_vecteur
        elseif(nommn(n)(1:lmn(n)).eq.'tenseur')then
          call ini_tenseur
        elseif(nommn(n)(1:lmn(n)).eq.'decoration')then
          call ini_decor
        elseif(nommn(n)(1:lmn(n)).eq.'fonction')then
          call ini_fonction
        elseif(nommn(n)(1:lmn(n)).eq.'solution')then
          call ini_solution
        elseif(nommn(n)(1:lmn(n)).eq.'menu')then
          call ini_menu  ! mise a jour eventuelle 
        endif
      endif
      end
