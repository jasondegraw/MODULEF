      subroutine resimg (name)
      character*(*) name
c-----------------------------------------------------------------------
c      --
c     restaure sur l'ecran l'image qui est sur le fichier disque  name
c-----------------------------------------------------------------------
      integer*2   brl,size(2),sizefile(2),hplane,
     +            groups,header(8),version(2)
      integer*4 bps,so,err
      equivalence (header(5),bps),(header(7),so)
      integer*4 attribsfile,attribs,bitmapfile,bitmap,st
      integer*4 taco(0:255),i
      logical created,lgq
      integer*2 sw(4),do(2)
      include '/sys/ins/gpr.ins.ftn'
      print *,'resimg : lecture de la bitmap file ',name
      err = 0
      err = err + 1
      call gpr_$inq_bitmap(bitmap,st)
      if(st.ne.0) goto 1000
      attribs = gpr_$attribute_block (bitmap,st)
      err = err + 1
      if(st.ne.0) goto 1000
      call gpr_$allocate_attribute_block(attribsfile,st)
      if(st.ne.0) goto 1000
      call gpr_$inq_bitmap_dimensions(bitmap,size,hplane,st)
      sizefile(1)=size(1)
      sizefile(2)=size(2)
      err = err + 1
      if(st.ne.0) goto 1000
      call gpr_$open_bitmap_file(gpr_$readonly,name,int2(len(name)),
     +                           version,sizefile,groups,
     +                           header,attribsfile,
     +                           bitmapfile,created,st)
      if(st.ne.0) then
        print *,' erreur ouverture de la bitmap file ',name
        goto 1000
      endif
c      print *,' bitmap ',size,hplane
c      print *,' bitmapfile ',sizefile
c      print *,'header apres',(header(i),i=1,4),bps,so
      if(header(1).ne.hplane+1) then
       print *,'les nombres de plan ne sont pas compatible'
       goto 999
      endif
      call gpr_$inq_coordinate_origin(do,st)
                                  if(st.ne.0) goto 2000
      sw(1) = 0
      sw(2) = 0
      sw(3) = min(size(1),sizefile(1))
      sw(4) = min(size(2),sizefile(2))
c      print *,' sw =',sw,' do =',do
      lgq=gpr_$acquire_display(st)
                                  err = err + 1
                                  if(st.ne.0) goto 2000
      call gpr_$set_attribute_block (attribsfile,st)
                                  err = err + 1
                                  if(st.ne.0) goto 2000
      call gpr_$inq_bitmap_file_color_map(bitmapfile,0,int2(256),
     +                                    taco,st)
                                  err = err + 1
                                  if(st.ne.0) goto 2000
      call gpr_$set_color_map(0,int2(256),taco,st)
                                  err = err + 1
                                  if(st.ne.0) goto 2000
      call gpr_$pixel_blt(bitmapfile,sw,do,st)
                                  err = err + 1
                                  if(st.ne.0) goto 2000
      call gpr_$set_attribute_block (attribs,st)
                                  err = err + 1
                                  if(st.ne.0) goto 2000
      call gpr_$release_display(st)
                                  err = err + 1
                                  if(st.ne.0) goto 2000
999   call gpr_$deallocate_bitmap(bitmapfile,st)
                                  err = err + 1
                                  if(st.ne.0) goto 1000
      call gpr_$deallocate_attribute_block(attribsfile,st)
      if(st.ne.0) goto 1000
      return
1000  print *,'erreur resimg_new ',err
      call print_err('savimg',st)
      return
2000  call gpr_$force_release(st)
      print *,'erreur resimg_new ',size,hplane,' err = ',err
      call print_err('savimg',st)
      goto 999
      end
