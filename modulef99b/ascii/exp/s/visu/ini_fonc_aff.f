      subroutine ini_fonc_aff
       include 'td2d.ins'
      external pticod
      integer pticod
c ====================================================================== 
      if(dimf.eq.2)then
        call bonoff(pticod(d2_fonc),.true.)
        call bonoff(pticod(d3_fonc),.false.)
      else
        call bonoff(pticod(d2_fonc),.false.)
        call bonoff(pticod(d3_fonc),.true.)
      endif
      if(choixf.eq.courbe_fonc)then
        call bonoff(pticod(courbe_fonc),.true.)
        call bonoff(pticod(surface_fonc),.false.)
      else
        call bonoff(pticod(courbe_fonc),.false.)
        call bonoff(pticod(surface_fonc),.true.)
      endif
      if(typf.eq.cartesienne_fonc)then
        call bonoff(pticod(cartesienne_fonc),.true.)
        call bonoff(pticod(spherique_fonc),.false.)
        call bonoff(pticod(cylindrique_fonc),.false.)
      elseif(typf.eq.spherique_fonc)then
        call bonoff(pticod(cartesienne_fonc),.false.)
        call bonoff(pticod(spherique_fonc),.true.)
        call bonoff(pticod(cylindrique_fonc),.false.)
      elseif(typf.eq.cylindrique_fonc)then
        call bonoff(pticod(cartesienne_fonc),.false.)
        call bonoff(pticod(spherique_fonc),.false.)
        call bonoff(pticod(cylindrique_fonc),.true.)
      endif
      call setcur(pticod(min1_fonc),-1.e+5,1.e+5,minp(1))
      call setcur(pticod(max1_fonc),-1.e+5,1.e+5,maxp(1))
      call setcur(pticod(step1_fonc),0.,1000.,stepp(1))
      call setcur(pticod(min2_fonc),-1.e+5,1.e+5,minp(2))
      call setcur(pticod(max2_fonc),-1.e+5,1.e+5,maxp(2))
      call setcur(pticod(step2_fonc),0.,1000.,stepp(2))

      call setitm(pticod(equa1_fonc),equa(1)(1:lequa(1)))
c      call instxt(pticod(equa1_fonc),equa(1)(1:lequa(1)))
c      call afftxt(pticod(equa1_fonc))
      call setitm(pticod(equa2_fonc),equa(2)(1:lequa(2)))
c      call instxt(pticod(equa2_fonc),equa(2)(1:lequa(2)))
c      call afftxt(pticod(equa2_fonc))
      call setitm(pticod(equa3_fonc),equa(3)(1:lequa(3)))
c      call instxt(pticod(equa3_fonc),equa(3)(1:lequa(3)))
c      call afftxt(pticod(equa3_fonc))
      call setitm(pticod(name_fonc),namf(1:lnamf))
c      call instxt(pticod(name_fonc),namf(1:lnamf))
c      call afftxt(pticod(name_fonc))
      end
