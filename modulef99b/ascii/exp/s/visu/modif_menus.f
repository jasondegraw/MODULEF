      subroutine modif_menus(ptbut,norm,gstb)
      logical norm,gstb
      integer ptbut
c     modification de la presentation selon norm et gst
c     si norm=.true. on flip-flop le flag normal
c     si gstb=.true. on flip-flop le flag gstbut
       include 'td2d.ins'
      external prpmn
      integer prpmn
c==========================================================
      real pads(4),menus(4),genera(4),ecra(4),gestio(4)
      integer i,ptf
      character*64 nommn(8)
      integer lnommn(8),nmn
      
      call commen('MODIF_MENUS')
      nmn=8  
      call inqstk('fmenus',nommn,lnommn,nmn) ! sauve les menus de la fenetre 'fmenus' 
      if(gstb)then  ! change la gestion de l'ecran bouton/touches 
        gstbut=.not.gstbut
        if(gstbut)then    ! on met l'etat sur lequel on arriverait si on cliquait le bouton
          call  setitm(ptbut,'Gestion\\TOUCHES')
        else
          call  setitm(ptbut,'Gestion\\BOUTONS')
        endif
        call initf(ecra,pads,menus,genera,gestio)
        if(gstbut)then   ! gestion avec BOUTONS et TOUCHES 
          call instxt(outfil,
     +   'Gestion de l''ecran par des BOUTONS et les TOUCHES')          #FR
c    +   'Screen managing with BUTTONS and KEYS')                       #GB
          call movefn('fmenus',menus)       
          call prp_menus
          call ini_menus
          call fenmn('fgestion',gestio)
          i=prpmn('gestion','fgestion')
          i=prpmn('pgestion','fgestion')
          if(norple)then   ! presentation normale de l'ecran 
            call pushmn('gestion')           ! on remet gestion par boutons 
          else             ! presentation plein ecran 
            call pushmn('pgestion')          ! on remet gestion par boutons 
          endif
        else            ! gestion avec TOUCHES uniquement  
          call instxt(outfil,
     +    'Gestion de l''ecran par les TOUCHES uniquement')             #FR
c    +    'Screen managing with KEYS only')                             #GB
          call popfn('fgestion',0)       ! on suprime la gestion par boutons 
          call movefn('fmenus',menus)       
          call prp_menus
          call ini_menus
        endif
        call prp_menus
      elseif(norm)then        ! modif flag ecran normal/ plein ecran 
        norple=.not.norple
        call initf(ecra,pads,menus,genera,gestio)
        call popfn('fgestion',0)       ! on suprime la gestion par boutons 
        call popfn('fgeneral',0)       ! suprime fenetre general 
        call popfn('fmenus',0)   ! suprime la fenetre fmenu
        call fenmn('fgestion',gestio)
        call fenmn('fgeneral',genera)
        call fenmn('fmenus',menus)
        call movefn('fecran',ecra)
        call movefn('fpads',pads)
        i=prpmn('gestion','fgestion')
        i=prpmn('pgestion','fgestion')
        call prp_menus
        if(norple)then   ! presentation normale de l'ecran 
          i=prpmn('normal','fgeneral')      ! met le menu normal 
          call pushmn('normal')
          if(gstbut)then   ! gestion avec BOUTONS et TOUCHES 
            call pushmn('gestion')           ! on remet gestion par boutons 
          endif
        else             ! presentation plein ecran 
          i=prpmn('full','fgeneral')       ! met le menu full 
          call pushmn('full')
          if(gstbut)then   ! gestion avec BOUTONS et TOUCHES 
            call pushmn('pgestion')           ! on remet gestion par boutons 
          endif
        endif
        do i=1,nmn  ! on refait la pile pour la fenetre 'fmenus' 
          call pushmn(nommn(i)(1:lnommn(i)))
          call ini_menus
        enddo
      endif
      call afftxt(outfil)
      call inqxbt(ptecran,ecran)  ! taille du bouton ecran utilisable en c.m. 
c      print*,'modif_menus:  ecran=',ecran,' ptecran=',ptecran
      do i=1,level
        ptf=stkfen(i)
        if(etafen(ptf).eq.allume)then
          f(1,ptf)=ecran(1)+rf(1,ptf)*(ecran(2)-ecran(1))
          f(2,ptf)=ecran(1)+rf(2,ptf)*(ecran(2)-ecran(1))
          f(3,ptf)=ecran(3)+rf(3,ptf)*(ecran(4)-ecran(3))
          f(4,ptf)=ecran(3)+rf(4,ptf)*(ecran(4)-ecran(3))
        endif
      enddo
      call commen('FIN MODIF_MENUS')
      end
