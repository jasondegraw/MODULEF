      subroutine ini_solution(cofsol,echsol)
      real cofsol
      integer echsol
      include 'td2d.ins'
      external pticod
      integer pticod
c ======================================================================

      call commen('INI_SOLUTION')
c      print*,'INI_SOLUTION'
      call valcur(pticod(coef_solut),cofsol)
      call valcur(pticod(ech_solut),float(echsol))
      end

