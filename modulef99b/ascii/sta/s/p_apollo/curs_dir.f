      subroutine curs_dir(ix,iy,event_data,mouse,n)
      integer n
      character event_data*1
      character*1 mouse(3) ! les 3 caracteres rendus 
C                         ! par les 3 boutons de la souris
      real ix,iy
      include '/sys/ins/base.ins.ftn'
c      include '/sys/ins/smdu.ins.ftn'
      include '/sys/ins/error.ins.ftn'
      include '/sys/ins/gpr.ins.ftn'
c     apollo en mode direct
      integer*2 key_set(16),event_type,position(2),size(2)
      integer st,ist
      logical lbidon,lgq
      common /bensapollo_ecran/ size
      common/coef_apollo/coef,taille_cm,size_scrn,mode,pad_g
      real coef,taille_cm,size_scrn(2)
      integer*2 mode,pad_g
      real dx,dy
      integer*2 inquire(32),disp_len_r
      include  'key_board.ins'
      data key_set/0,16#ff00,16#ffff,16#ffff,16#cde0,0,16#00ff,-1,8*-1/
c      data key_set/16*-1/
c
c
      call gpr_$enable_input(gpr_$keystroke ,key_set,st)
      call print_error('curs_dir:gpr_$enable_input',st)
      call gpr_$enable_input(gpr_$locator   ,key_set,st)
      call print_error('curs_dir:gpr_$enable_input',st)
      call gpr_$enable_input(gpr_$buttons   ,key_set,st)
      call print_error('curs_dir:gpr_$enable_input',st)
      call gpr_$enable_input(gpr_$entered_window,key_set,st)
      call print_error('curs_dir:gpr_$enable_input',st)
11     continue
       lgq=gpr_$acquire_display(ist)
       call print_error('curs_dir:gpr_$acquire_display',ist)
       call gpr_$set_cursor_active(.true.,ist)
       call print_error('curs_dir:gpr_$set_cursor_active',ist)
       if(ist.ne.0)then
         call gpr_$release_display(ist)
         stop  'curs_dir'
       endif
10     continue
       lbidon =  gpr_$event_wait(event_type,event_data,position,st)
       if(event_type.eq.gpr_$no_event)then
         call gpr_$release_display(ist)
         goto 11
       elseif (event_type.eq.gpr_$entered_window) then
c       verif si taille fenetre a bouger
        call gpr_$inq_disp_characteristics(mode,pad_g,
     +          int2(64),inquire,disp_len_r,ist)
        dx=inquire(5)/coef
        dy=inquire(6)/coef
        if(dx.ne.size_scrn(1) .or. dy.ne.size_scrn(2))then
           event_data=redraw
           size_scrn(1)=dx
           size_scrn(2)=dy
         else
           goto 10
         endif
       elseif (event_type.eq.gpr_$locator) then
         call gpr_$set_cursor_position(position,ist)
         call print_error('curs_dir:gpr_$set_cursor_position',ist)
         goto 10
       elseif (event_type.eq.gpr_$keystroke) then
c        traitement des touches des fleches
c        print*,'locateur:',ichar(event_data)
         if(ichar(event_data).gt.127) then
cx           if(event_data.eq.curs_down) then
cx             position(1)=position(1)
cx             position(2)=max(0,position(2)        -2)
cx           else if(event_data.eq.curs_left) then
cx             position(1)=max(0,position(1)        -2)
cx             position(2)=position(2)
cx           else if(event_data.eq.curs_right) then
cx             position(1)=min(size(1),position(1) +2)
cx             position(2)=position(2)
cx           else if(event_data.eq.curs_up) then
cx             position(1)=position(1)
cx             position(2)=min(size(2),position(2) +2)
cx           elseif(event_data.eq.return)then
           if(event_data.eq.return)then
             event_data=cr
             call gpr_$set_cursor_position(position,ist)
             goto 100
           elseif(event_data.eq.back_space)then
             event_data=bs
             call gpr_$set_cursor_position(position,ist)
             goto 100
           else
             call gpr_$set_cursor_position(position,ist)
             goto 100
           end if
           call gpr_$set_cursor_position(position,ist)
           call print_error('curs_dir:gpr_$set_cursor_position'
     +                  ,ist)
           goto 10
         endif
       else   ! c'est la "mouse" .
         call gpr_$set_cursor_position(position,ist)
c         caracteres rendus par les 3 boutons de la souris
          if(event_data.eq.'A')then
            event_data=mouse(1)
          elseif(event_data.eq.'B')then
            event_data=mouse(2)
          elseif(event_data.eq.'C')then
            event_data=mouse(3)
          else
            goto 10
          endif
       endif
100   continue
      call gpr_$set_cursor_active(.false.,ist)
      call gpr_$release_display(ist)
      call gpr_$disable_input(gpr_$buttons   ,st)
      call gpr_$disable_input(gpr_$locator   ,st)
      call gpr_$disable_input(gpr_$keystroke ,st)
      call gpr_$disable_input(gpr_$entered_window ,st)
      ix=position(1)
      iy=size(2)-position(2)
c      print*,'curs_dir=',ichar(event_data)
      ix=ix/coef
      iy=iy/coef

      end
