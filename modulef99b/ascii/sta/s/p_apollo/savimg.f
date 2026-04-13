      subroutine savimg(name)
      character*(*) name
c-----------------------------------------------------------------------
c      --
c     sauve l'image qui est sur l'ecran sur le fichier disque  name
c-----------------------------------------------------------------------
      include '/sys/ins/gpr.ins.ftn'
 
      integer*2 header(8)
      integer bps,so
      equivalence (header(5),bps),(header(7),so)
      integer attribsfile,attribs,bitmapfile,bitmap,st
      integer i,lname,ietiq,taco(0:255)
      logical created,lgq,clipping
      integer*2   brl,size(2),sizefile(2),hplane,
     +            groups,version(2)
      integer*2 sw(4),doo(2)
      integer longg
      external longg
        
      call getunf(ietiq,name,'.bmf')
cx      close(ietiq,status='keep')
      close(ietiq,status='delete')
      lname=longg(name)
      print *,'SAVIMG : ecriture de la bitmap file "',name(1:lname),'"'
      call gpr_$inq_bitmap(bitmap,st)
      if(st.ne.0) goto 1000
      attribs = gpr_$attribute_block (bitmap,st)
      if(st.ne.0) goto 1000
      call gpr_$inq_color_map(0,int2(256),taco,st)
      if(st.ne.0) goto 1000
      call gpr_$allocate_attribute_block(attribsfile,st)
      if(st.ne.0) goto 1000
      call gpr_$set_attribute_block (attribsfile,st)
      if(st.ne.0) goto 1000
      call gpr_$inq_bitmap_dimensions(bitmap,size,hplane,st)
      print*,'hplane=',hplane,' lname=',lname
10    sizefile(1)=size(1)
      sizefile(2)=size(2)
      if(st.ne.0) goto 1000
      version(1) =1
      version(2) =1
      groups     = 1
      header(1)  = hplane+1
      header(2)  = 1
      header(3)  = 0
      header(4)  = 0
      bps        = 0
      so         = 0
c      print *,'header avant',(header(i),i=1,4),bps,so
      call gpr_$open_bitmap_file(gpr_$update,name,int2(lname),
     +                           version,sizefile,groups,
     +                           header,attribsfile,
     +                           bitmapfile,created,st)
      if(st.ne.0) then
        print *,'ERREUR ouverture de la bitmap file "',name(1:lname),'"'
        goto 1000
      endif
c      print *,'header apres',(header(i),i=1,4),bps,so
      if(.not.created) then
        call gpr_$deallocate_bitmap(bitmapfile,st)
                                  if(st.ne.0) goto 1000
        call name_$delete_file(name,int2(lname),st)
                                  if(st.ne.0) goto 1000
        print *,'le fichier existe deja. On l''a detruit'
        goto 10
      endif
      call gpr_$inq_coordinate_origin(sw,st)
                                  if(st.ne.0) goto 2000
      sw(3) = size(1)
      sw(4) = size(2)
      doo(1) = 0
      doo(2) = 0
c      print *,' sw =',sw,' doo =',doo
      lgq=gpr_$acquire_display(st)
                                  if(st.ne.0) goto 2000
      call gpr_$set_bitmap(bitmapfile,st)
                                  if(st.ne.0) goto 2000
      call gpr_$set_clipping_active(.false.,st)
                                  if(st.ne.0) goto 2000
      call gpr_$pixel_blt(bitmap,sw,doo,st)
                                  if(st.ne.0) goto 2000
      call gpr_$set_bitmap_file_color_map(bitmapfile,0,int2(256)
     +                                   ,taco,st)
                                  if(st.ne.0) goto 2000
      call gpr_$set_bitmap(bitmap,st)
                                  if(st.ne.0) goto 2000
      call gpr_$set_clipping_active(clipping,st)
                                  if(st.ne.0) goto 2000
      call gpr_$release_display(st)
                                  if(st.ne.0) goto 2000
999   call gpr_$deallocate_bitmap(bitmapfile,st)
                                  if(st.ne.0) goto 1000
      call gpr_$set_attribute_block (attribs,st)
      if(st.ne.0) goto 1000
      call gpr_$deallocate_attribute_block(attribsfile,st)
      if(st.ne.0) goto 1000
      return
1000  print *,'erreur SAVIMG_NEW "',name(1:lname),'"'
      call print_err('savimg',st)
      return
2000  call gpr_$force_release(st)
      print *,'erreur SAVIMG_NEW ',size,hplane,'  "',name(1:lname),'"'
      call print_err('savimg',st)
      goto 999
      end
 
