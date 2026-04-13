      subroutine prp_menus
      integer i
      include 'td2d.ins'
      external prpmn
      integer prpmn

      if(.not. in_soft)then
        i= prpmn('menu','fmenus')
        i= prpmn('visu3d','fmenus')
        i= prpmn('lecture','fmenus')
        i= prpmn('comment_voir','fmenus')
        i= prpmn('decoration','fmenus')
        i= prpmn('fonction','fmenus')
        i= prpmn('solution','fmenus')
        i= prpmn('isovaleurs','fmenus')
        i= prpmn('couleur','fmenus')
        i= prpmn('def_coupe','fmenus')
        i= prpmn('deformees','fmenus')
        i= prpmn('vecteur','fmenus')
        i= prpmn('tenseur','fmenus')
      endif
      end
