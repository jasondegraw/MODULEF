      subroutine aldyin (m,lm)
      integer lm,m(*)
c-----------------------------------------------------------------------
c     but : initialisation de allocateur dymanique
c-----------------------------------------------------------------------
c     in : m(1:lm) tableau dans lequel on veut allouer des sous tableaux
c           lm taille de m
c-----------------------------------------------------------------------
c    programmeur f.Hecht INRIA le 13/05/1985
c
      integer debut,nnn,iout
      parameter (debut=7,nnn=5,iout=6)
         
      common/aldyyy/maxsiz
      integer maxsiz

      call espion('ALDYIN')
      if(lm.le.20) then
       write (*,*) ' the size of the array is less than 21'
       write (*,*) ' fatal error aldyin stop'
       call tilt
      endif
      m(1)=debut
      m(2)=lm
      m(3)=debut
      m(4)=debut
      m(nnn)  = 0
      m(iout) = 6
      m(debut  )=-lm-1
      m(debut+1)=1
      m(debut+2)=1
      m(debut+3)=1
      maxsiz=lm
      end
