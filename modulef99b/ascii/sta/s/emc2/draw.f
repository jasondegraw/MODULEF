      subroutine draw(c)
      real c(0:5)
c
c     trace c
c
      include 'emc2_cr8.ins'
c
      logical drawp,drawd,drawc,drawa,draws,drawsp,l
      external drawp,drawd,drawc,drawa,draws,drawsp
c
      if(c(0).eq.vide)then
        return
      elseif(c(0).eq.droite) then
        l = drawd (c)
      elseif(c(0).eq.point) then
        l = drawp (c)
      elseif(c(0).gt.point) then
        l = drawc (c)
      elseif(c(0).eq.arc)then
        l = drawa (c)
      elseif(c(0).eq.segmen)then
        l = draws (c)
      elseif(c(0).eq.spline)then
        l=drawsp(c)
      endif
      return
      end
