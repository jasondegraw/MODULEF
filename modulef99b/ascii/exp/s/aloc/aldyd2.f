      subroutine aldyd2 (m,lmot,p)
      integer m,lmot,p
      call aldydl (m,lmot*(p-1)+1)
      end
