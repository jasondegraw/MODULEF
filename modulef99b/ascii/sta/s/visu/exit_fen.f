      subroutine exit_fen(ptf)
      integer ptf
      include 'td2d.ins'
c ======================================================================
      integer i

      etafen(ptf)=detrui
      call facf(f(1,ptf))
      if(fmark.eq.ptf)fmark=0
      do i=nlev,2,-1
        call afiche(-levl(i))
      enddo
      do i=lev+1,level
        stkfen(i-1)=stkfen(i)
      enddo
      level=level-1
      nlev=nlev-1
      if(nlev.gt.0)then
        lev=levl(nlev)
      else
        lev=0
      endif
      call ini_menus
      end
