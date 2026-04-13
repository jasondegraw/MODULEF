      subroutine noirci(rec)
      real rec(4)
      logical f2,f3,fz
c
c     elle remplit le rectangle rec en couleur du fond
c     rec= xmin,xmax,ymin,ymax (en c.m.)
c
      include 'emc2_commons.ins'
c
c     couleur du fond (0)
c
c     inq des flag de clip
      call inqclp(f2,f3,fz)
      call clip(.false.)
      call ligh3(-1,-1,fond)
      call debfac(1)
        call linsrn(rec(1),rec(3),rec(2),rec(3))
        call linsrn(rec(2),rec(3),rec(2),rec(4))
        call linsrn(rec(2),rec(4),rec(1),rec(4))
        call linsrn(rec(1),rec(4),rec(1),rec(3))
      call finfac
      call clip(f2)
      return
      end
