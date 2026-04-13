      subroutine clique_fen(xcm,ycm)
      real xcm,ycm
c     quelle fenetre a-t-on montre
c     en in:
c      xcm,ycm = position du clique en cm.
c     en out:
c        mise a jour de lev = niveau de la fenetre cliquee ( 0 si clique a cote )
c                      levl(*),nlev = pile des nlev niveaux de fenetres touchees par la fenetre marquee
c                      la fenetre marquee est au niveau 1
       include 'td2d.ins'
c ======================================================================
      integer i,ptf

      nlev=0
      levl(1)=0
      lev=0     ! lev = premiere fenetre 
      do i=level,1,-1
        ptf=stkfen(i)
        if(  xcm.ge.f(1,ptf).and.xcm.le.f(2,ptf)
     +  .and.ycm.ge.f(3,ptf).and.ycm.le.f(4,ptf) )then
          nlev=1
          levl(nlev)=i
          call touch_fen(i) ! empile les fenetres qui touchent la fenetre de niveau i 
          lev=levl(1)
          return
        endif
      enddo
      end
