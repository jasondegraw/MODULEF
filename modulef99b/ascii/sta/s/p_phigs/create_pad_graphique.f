      subroutine create_pad_graphique(pad_graphics)
      integer pad_graphics
 
      save
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/error.ins.ftn'
      include '/sys/ins/pad.ins.ftn'
 
      integer*2   pad_g
      integer*2   size(2), h_plane, unit_or_pad
      integer     mode, direct, ist
      parameter   (direct = 5)
      integer*2   pad_init(4), x_offset, y_offset
      integer*2   window(4), window1(4)
      integer     line, eof_linenum
      real        offset
      parameter   (offset = 0.8)
 
 
c --- inquire taille de l'ecran et nombre de plans
 
      call inq_screen(size, h_plane)
      unit_or_pad = int2(1)
      mode        = direct
 
c --- inquire taille du pad initial
 
      call pad_$pop_push_window(unit_or_pad, int2(1), .true., ist)
      call pad_$set_scale(unit_or_pad, int2(1), int2(1), ist)
      call pad_$inq_full_window(unit_or_pad, int2(1), pad_init, ist)
      call pad_$inq_view(unit_or_pad, int2(1), line, eof_linenum,
     &                   x_offset, y_offset, ist)
      call pad_$inq_full_window(unit_or_pad, int2(1), window, ist)
 
      window(1)  = 0
      window(2)  = 0
      window(3)  = size(1)
      window(4)  = size(2)*offset
      window1(1) = window(4) + 7
      window1(2) = 0
      window1(3) = window(3)
      window1(4) = int2(float(size(2))*(1.-offset)) - 37
 
      call pad_$set_full_window(unit_or_pad, int2(1), window1, ist)
      call pad_$create_window('pad_graphics', int2(0), pad_$transcript,
     &                        int2(1), window, pad_g, ist)
      call pad_$set_auto_close(pad_g, int2(1), .true., ist)
      pad_graphics = pad_g
      return
 
      entry close_pad_graphics
 
      call stream_$close(pad_g, ist)
      call pad_$set_full_window(unit_or_pad,int2(1),pad_init,ist)
      call pad_$set_view(unit_or_pad,int2(1),line,x_offset,y_offset,ist)
      call pad_$set_scale(unit_or_pad,int2(0),int2(0),ist)
      end
