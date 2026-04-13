      subroutine print_err(c,ist)
      character*(*) c
      if(ist.eq.0) then
c        print*,'pas d''erreur dans l''appel a ',c
      else
        call error_$print_name(ist,c,int2(len(c)))
      endif
      end
