      subroutine output_vf(iotype,ibuf,ibytes)
c
c     entry: call output(ibuf,ibytes)
c
c     exit:  the block of data is output to the file
c
c     called by:
c
c     calls: none
c
c
      integer iotype
%nolist
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/ios.ins.ftn'
      include '/sys/ins/pfm.ins.ftn'
%list
      integer*4 taille_irec1
      parameter (taille_irec1=30)
      integer*2 ios_id,i_pad
      integer*4 status
      integer*4 irec1(taille_irec1)
      common /phase2_ouput/ios_id,i_pad,irec1
c
      integer*4 ibytes,index,ilen
      integer*2 ibuf(0:*)
      integer ibscan
c
      integer*2 isuite,iplot,iprint,irff
      data isuite/0/,iplot/1/,iprint/2/,irff/3/
c
c     form feed
c
      if(ibytes.eq.0)then
         call ios_$put(ios_id,0,irff,2,status)
         if(status.ne.status_$ok)call pfm_$error_trap(status)
      else
c
c     print
c
         if(iotype.eq.0)then
            do index = 0,ibytes-1,2046
               call ios_$put(ios_id,ios_$partial_record_opt,
     *                       iprint,2,status)
               if(status.ne.status_$ok)call pfm_$error_trap(status)
               ilen = ibytes - index
               if(ilen.gt.2046)ilen = 2046
               call ios_$put(ios_id,0,ibuf(index/2),ilen,status)
               if(status.ne.status_$ok)call pfm_$error_trap(status)
            enddo
c
c     plot
c
         else
            ibscan = irec1(15)
            do index = 0,ibytes-1,ibscan
               call ios_$put(ios_id,ios_$partial_record_opt,
     *                       iplot,2,status)
               if(status.ne.status_$ok)call pfm_$error_trap(status)
               ilen = ibytes - index
               if(ilen.gt.ibscan)ilen = ibscan
               call ios_$put(ios_id,0,ibuf(index/2),ilen,status)
               if(status.ne.status_$ok)call pfm_$error_trap(status)
            enddo
         endif
      endif
      return
      end
