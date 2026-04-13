      integer function colorf(rf)
      integer rf
c
c     renvoie la couleur correspondant a la reference rf
c       codee en      r +256*v +(2**16)*b
c
      include 'emc2_cr8.ins'
c
      integer ir,iv,ib
 
      if(rf.eq.0) then
        ir = 255.*color(1,2)
        iv = 255.*color(2,2)
        ib = 255.*color(3,2)
      else
        ir = 255.*color(1,mod(abs(rf),16)+3)
        iv = 255.*color(2,mod(abs(rf),16)+3)
        ib = 255.*color(3,mod(abs(rf),16)+3)
      endif
 
      ir=min(max(ir,0),255)
      iv=min(max(iv,0),255)
      ib=min(max(ib,0),255)
 
c      print*,'colorf: rf=',rf,' r=',ir,' v=',iv,' b=',ib
      colorf=ir + 256*iv + (2**16)*ib
      end
