      subroutine zgfort(mem,rmem,dmem,sizmem,typpil,pile,nbpara)   
      integer sizmem,mem(sizmem)
      real rmem(sizmem) 
      double precision dmem(sizmem/2)
      integer nbpara,pile(nbpara),typpil(nbpara)
c     transition entre le language interpretatif et un appel a une subroutine fortran
      character*256 name
      integer nbcara,i
      integer chaine
      parameter(chaine=2)
                  
c      do i=1,nbpara
c        print*,'pile(',i,')=',pile(i),'  type(',i,')=',typpil(i)
c      enddo
      if(typpil(1).eq.chaine)then
        nbcara=mem(pile(1))
      else
        print*,'ZGFORT: ERREUR IL FAUT UNE STRING EN 1er PARAMETRE'
        RETURN
      endif
      do i=1,nbcara
        name(i:i)=char(mem(pile(1)+i))
      enddo
      
c      if(nbcara.gt.0)print*,' name="',name(1:nbcara),'"'
      if(name(1:nbcara).eq.'genf')then   ! appel de genf
        if(nbpara-1.ne.4)then
          print*,'############### erreur dans fortran nombre de'
     +      ,' parametres ',nbpara-1,' different de celui attendu: 4'
          print*,' pour l''appel a ''',name(1:nbcara),''''
        else
          call genf(mem(pile(2)),mem(pile(3)),mem(pile(4))
     +                          ,rmem(pile(5)))
        endif
      else
        print*,'ERREUR: FORT: nom inconnu "',name(1:nbcara),'"'
      endif
      end
