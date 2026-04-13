      subroutine send_image  (bitmap_image,bitmap_1,size,hi_plan)
 
      integer bitmap_image,bitmap_1,pt_bitmap_1,status
      integer*2 size(2),hi_plan,w(2,2),o(2),width_1,image
      pointer /pt_bitmap_1/image(1000 000)
 
      integer nbligne
 
      integer plot,print
      parameter (plot=1,print=0)
 
      integer i,kkk,j,k,i2
      integer clrcmd(4),outclr(2),irewnd(2),outrew,
     1              imux,outmux,icut(2),outcut,itoner
 
      data imux/-58576/
      data clrcmd/-25776,4,0,0/
      data irewnd/-25769,0/
      data icut/-25781,0/
      data mask16/65535/, mskall/-1/
      data mskout/32767/
      data tcolor/65536/
 
      call strvec_vf(irewnd(1),outrew,2)
      call strvec_vf(icut(1),outcut,2)
 
c      print*,'send_image:size=',size,hi_plan
      call gpr_$set_bitmap(bitmap_1,status)
      call print_error('gpr_$set_bitmap_1',status)
      o(1)= 0
      o(2)= 0
      w(1,1) = 0
      w(2,1) = 0
      w(1,2) = size(1)
      kkk = 1024
      call gpr_$inq_bitmap_pointer (bitmap_1,pt_bitmap_1,width_1,status)
      call print_error('gpr_$inq_bitmap_pointer',status)
c      print *,' width 1 =',width_1
      do itoner=0,hi_plan
        clrcmd(3) = ( size(2) + 199 ) / 200 !longueur du plot en inch
        clrcmd(4) = itoner * 256 + kkk
        kkk = 2048
        if(itoner.ne.1) call output_vf(print,outrew,4)
        call strvec_vf (clrcmd(1),outclr(1),4)
        call output_vf (print,outclr(1),8)
c        print *,' toner =',itoner,clrcmd
        do i2 = 0,size(2)-1,100
         w(2,1) = i2
         nbligne = min(100 , size(2)-i2)
         w(2,2) = nbligne
         call gpr_$bit_blt(bitmap_image,w,int2(itoner),o,int2(0),status)
         call print_error('gpr_$bit_blt',status)
         j = 1
         do k = 1,nbligne
           call output_vf(plot,image(j),int4(size(1)/8))
           j = j + width_1
         enddo
       enddo
c       print *,'nbligne =',nbligne,',w=',w,',k=',k,',j=',j
      enddo
      call gpr_$set_bitmap(bitmap_image,status)
      call print_error('gpr_$bitmap',status)
      return
      end
