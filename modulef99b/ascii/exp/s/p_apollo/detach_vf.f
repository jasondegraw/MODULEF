      subroutine detach_vf (kunit)
      include '/sys/ins/base.ins.ftn'
      include '/sys/ins/ios.ins.ftn'
      include '/sys/ins/pfm.ins.ftn'
      integer*4 taille_irec1
      parameter (taille_irec1=30)
      integer*2 ios_id,i_pad
      integer*4 status
      integer*4 irec1(taille_irec1)
      common /phase2_ouput/ios_id,i_pad,irec1
c
      call ios_$close(ios_id,status)
      if(status.ne.status_$ok)call pfm_$error_trap(status)
      end
