      subroutine aldyvf (m,string)
c      implicitnone
c-----------------------------------------
c     but : verifier les chainages de l'allocateur
c-----------------------------------------
c     in : m(1:lm) tableau dans lequel on veut allouer les sous tableaux
c-----------------------------------------
c    programmeur f.hecht inria le 13/05/1985
c
      integer nnn,iout
      parameter (nnn=5,iout=6)
      integer m(*)
      integer lm,i,j,libre,lbr,i0,nbesp,typesd,nbref
      character*(*) string
      logical ope
      lm = m(2)
      i0=1
      i=m(1)
      libre = 0
      nbesp=0
      inquire (m(iout),opened=ope)
      if(.not. ope) m(iout) = 6
10    continue
      if(i.le.lm) then
        nbesp = nbesp + 1
        if(m(i).gt.0) then
          nbref = mod(m(i+2),2**16)
          typesd =  m(i+2)/(2**16)
        else
          libre = libre +  1
        endif
        if(abs(m(i)).le.i) then
         write (m(iout),*)
     +        string,'fatal erreur aldyvf: erreur  dans les '
     +              ,'chainages en abs( m(',i,')) <>',i
         call tilt
         stop 'fatal error aldyvf '
        endif
        if(i0.ne.m(i+1)) then
          write (m(iout),*)
     +        string,'fatal error aldyvf : erreur dans les '
     +              ,'chainages aval en m(',i+1,') <>',i0
          call tilt
          stop 'fatal error aldyvf'
        endif
        i0=i
        i=abs(m(i))
        goto 10
      endif
      if(libre.gt.0) then
        i = m (3)
        i0= 1
        do 20 lbr=1,libre
         if(i.le.0.or.i.gt.m(2)-3) then
           write (m(iout),*) string,'fatal erreur aldyvf'
     +         ,': erreur  dans les chainages libres en m(',2,') et',i
           call tilt
           stop 'fatal error aldyvf '
         endif
         if(m(i+3).ne.i0) then
          write (m(iout),*) string,'fatal error aldyvf : erreur dans '
     +                     ,'les chainages libres  en m(',i+3,') <>',i0
     +          ,' aval '
          call tilt
          stop 'fatal error aldyvf'
         endif
         i0=i
         i=m(i+2)
20      continue
        if(i.ne.1)then
         write (m(iout),*) string,'fatal error aldyvf : erreur dans '
     +                    ,'les chainages libres en m(',i0,') <> 1'
         call tilt
         stop 'fatal error aldyvf'
        endif
      endif
      end
