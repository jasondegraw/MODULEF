      subroutine modif_ecran
      include 'td2d.ins'
      external prpmn,ptccod
      integer prpmn,ptccod
c==========================================================
      real pads(4),menus(4),genera(4),ecra(4),gestio(4)
      integer i,ptf

      call commen('<<<<<<<<<<<<<<<<<<< MODIF_ECRAN >>>>>>>>>>>>>>>>>>')
      if(existc)then   ! si il y a un curseur
        ptout=ptccod('outpad')
      else
        ptout=0
      endif
      call initf(ecra,pads,menus,genera,gestio)
      call fenmn('fgestion',gestio)
      call fenmn('fgeneral',genera)
      call fenmn('fmenus',menus)
      call fenmn('fecran',ecra)          ! pour que cela marche a l'init du soft 
      call fenmn('fpads',pads)

      call popfn('fgestion',0)
      call popfn('fgeneral',0)
      call popfn('fmenus',0)
      call popfn('fecran',0)
      call popfn('fpads',0)
      call clean
      call initf(ecra,pads,menus,genera,gestio)
      call fenmn('fgestion',gestio)
      call fenmn('fgeneral',genera)
      call fenmn('fmenus',menus)
      call fenmn('fecran',ecra)
      call fenmn('fpads',pads)
      i= prpmn('gestion','fgestion')
      i= prpmn('pgestion','fgestion')
      i= prpmn('normal','fgeneral')
      i= prpmn('full','fgeneral')
      i= prpmn('td2d_pads','fpads')
      i= prpmn('td2d_ecran','fecran')
      call prp_menus
c      call commen('MODIF_ECRAN PUSHMN TD2D_ECRAN')
c     mise a l'echelle des fenetres d'affichages
      call pushmn('td2d_ecran')  
c      call commen('MODIF_ECRAN FIN PUSHMN TD2D_ECRAN')
      if(.not. in_soft)then
        if(gstbut)then
          if(norple)then
            call pushmn('gestion')     
          else
            call pushmn('pgestion')     
          endif
        endif
        if(norple)then
          call pushmn('normal')  
          call pushmn('td2d_pads')  
          call pushmn('menu')     
          call ini_menus
        else
          call pushmn('full')  
        endif 
      endif 

      ptin=ptccod('inpad')
      ptecran=ptccod('screen')
      call inqxbt(ptecran,ecran)  ! taille du bouton ecran utilisable en c.m. 
      do i=1,level
        ptf=stkfen(i)
        if(etafen(ptf).eq.allume)then
          f(1,ptf)=ecran(1)+rf(1,ptf)*(ecran(2)-ecran(1))
          f(2,ptf)=ecran(1)+rf(2,ptf)*(ecran(2)-ecran(1))
          f(3,ptf)=ecran(3)+rf(3,ptf)*(ecran(4)-ecran(3))
          f(4,ptf)=ecran(3)+rf(4,ptf)*(ecran(4)-ecran(3))
        endif
      enddo
      call commen('<<<<<<<<<<<<<<<<<< FIN MODIF_ECRAN >>>>>>>>>>>>>>>>')
      end
