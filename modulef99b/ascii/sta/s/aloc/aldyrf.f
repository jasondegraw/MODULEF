      subroutine aldyrf (m,p)
      integer m(*),p
c-----------------------------------------------------------------------
c     add une reference un tableau
c-----------------------------------------------------------------------
      integer nnn,iout
      parameter (nnn=5,iout=6)
      integer i,j
      logical erreur
      i = p - 4
      if(m(nnn).ge.3) write (m(iout),*) ' mark at ',p
      if ( m(i).le.0  .or.  m(i+1).le.0  .or.  m(i+1).ge.m(2) ) then
        erreur = .true.
      else
        erreur = i.ne.abs( m( m(i+1) ) )
      endif
      if(.not.erreur ) then
        m(i+2)=m(i+2)+1
      else
        if(m(nnn).ne.0) write (m(iout),*)'WARNING aldyrf: you reference'
     &         ,' a unknown array ',p
      endif
      end
