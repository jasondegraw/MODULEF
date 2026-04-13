      subroutine bd3bd
c
      include 'emc2_commons.ins'
c
c     elle convertie la bd de appli3 en bd standart
c
      if(typebd.eq.const)then
        call scrtch('BD3BD:ON EST DEJA DANS LE TYPE CONST DE BD')
        return
      endif
      call bd3bd2
      call bd2bd
c     compression de la bd
      call compres
      end
