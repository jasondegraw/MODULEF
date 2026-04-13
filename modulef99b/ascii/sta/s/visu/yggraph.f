      subroutine yggraph(gener,sizgen,mem,rmem,dmem,sizmem,start
     +    ,stack,rstack,dstack,typstk,debstr,finstr
     +    ,ptstk,pt,contexte,indir,debdyn,ires)
      include 'bds.ins'
      include 'td2d.ins'
      include 'genere.ins'
      integer sizgen,sizmem,start,svfil
      integer gener(sizgen),mem(sizmem)
      real    rmem(sizmem)   
      double precision dmem(sizmem/2)
      integer ptstk,pt,ires,contexte,debdyn
      integer stack(mxstk)
      real rstack(mxstk)
      double precision dstack(mxstk)
c     type de l'information en pile
      integer typstk(mxstk)
c     debut et fin des sous chaines
      integer debstr(mxstk),finstr(mxstk)
      character*1 indir
      integer tab(maxref)
c================================================================
      external ygcode,ygtype,motcle,lire_obj,stereo,valmotcle
      external xgnumm,longg,get_obj,find_obj,iinfo,zfndtc
      character*12 ygcode
      character*12 ygtype
      character*32 motcle
      integer valmotcle,get_obj,find_obj
      integer lire_obj,stereo,longg,iinfo,zfndtc
      logical xgnumm
c================================================================
      save
      integer mxxpnd
      parameter(mxxpnd=256)
      integer nbpara,nufonc,adrc,ptf,adr1,fin1,typag,prec
      integer ptbut,adr_decor,na,nf,ns,lbuf
      integer lxbuf(mxxpnd),xpto(mxxpnd),nbxbuf,colfnd,coltxt
      integer i,j,k,l,i1,i3,l1,l2,n,bornes(3),status,pto,iparam
      integer deb1,iival,ordre
      integer ltxt_decor
      real dv,bb,rr,vv,x1,x2,y1,y2
      real p1com(3),p2com(3),p3com(3)
      real cofsol
      integer echsol
      logical ctypc,skin
      real box(6)
      real ecart,dx,dy,p0(3)
      real obsph(3)        ! Angle/ox (quelconque)                            
                           ! Angle elevation/xoy [ -pi/2 ... pi/2 ]           
                           ! Distance/pvu ( >=0 )                             
      character*256 txt_decor
      character*256 buf
      character*128 chaine1,chaine2
      character*128 xbuf(mxxpnd)
      character*4  typcle,stypcle
      character*1 dimc

      ires=0  ! retour ok
      nbpara=gener(pt+1)
      nufonc=gener(pt+2)-1000
      if(ptstk-nbpara.lt.0)then
        print*,'GRAPHIQUE:ERREUR PROBABLE: ptstk-nbpara=',ptstk-nbpara
        print*,'      numero de la fonction=',nufonc
      endif
      if(debug)then
        print*,' *## FONCTION_GRAPHIQUE nombre de parametres',nbpara
     +        ,' numero de la fonction=',nufonc
     +        ,' ptstk=',ptstk
        buf=motcle(nufonc+1000,l)
        if(l.gt.0)then
          print*,'    nom de la fonction "',buf(1:l),'"'
        else
          print*,'    FONCTION INCONNU DE MOTCLE:',nufonc+1000
        endif
        if(nbpara.gt.0) print*,' Pile des parametres:'
        do i=1,nbpara
          print*,'    stack(',i,') =',stack(ptstk-nbpara+i)
     +              ,' rstack(',i,')=',rstack(ptstk-nbpara+i)
     +              ,' typstk(',i,')=',typstk(ptstk-nbpara+i)
        enddo
        buf=motcle(contexte,l)
        print*,' Contexte general   =',contexte,'  --> "',buf(1:l),'"'
      endif
      pt=pt+3
      goto(5001,5002,5003,5004,5005,5006,5007,5008,5009,5010,5011,5012,
     +5013,5014,5015,5016,5017,5018,5019,5020,5021,5022,5023,5024,5025,
     +5026,5027,5028,5029,5030,5031,5032,5033,5034,5035,5036,5037,5038,
     +5039,5040,5041,5042,5043,5044,5045,5046,5047,5048,5049,5050,5051,
     +5052,5053,5054,5055,5056,5057,5058,5059,5060,5061,5062,5063,5064,
     +5065,5066,5067,5068,5069,5070,5071,5072,5073,5074,5075,5076,5077,
     +5078,5079,5080,5081,5082,5083,5084,5085,5086,5087,5088,5089,5090,
     +5091,5092,5093,5094,5095,5096,5097,5098,5099,5100,5101,5102,5103,
     +5104,5105,5106,5107,5108,5109,5110,5111,5112,5113,5114,5115,5116,
     +5117,5118,5119,5120,5121,5122,5123,5124,5125,5126,5127,5128,5129,
     +5130,5131,5132,5133,5134,5135,5136 ),nufonc
      print*,'ERROR  FONCTION GRAPHIQUE INCONNUE:',nufonc+1000          #FR
c     print*,'ERROR  UNKNOWN GRAPHICAL FUNCTION :',nufonc+1000          #GB
      ires=1
      return
c
5001   continue
       if(debug)print*,'color'
       if(contexte.eq.isovaleurs)then
         i=stack(ptstk-nbpara+1)  ! numero de la couleur a changer
         i=max(min(i,datacolor),1)
         do k=1,3
           colors(k,i)=rstack(ptstk-nbpara+k+1)
         enddo
         call ini_coul
         call initbas(fmark,1) ! init partielle des bases
         ptiso=0
         call ctrl_iso
         if(debug)print*,'isovaleur color ',i
       elseif(contexte.eq.decoration)then   ! decoration
         coucom(1)=rstack(ptstk-nbpara+1)
         coucom(2)=rstack(ptstk-nbpara+2)
         coucom(3)=rstack(ptstk-nbpara+3)
         if(debug)print*,'decoration color ',coucom
       endif
       ptstk=ptstk-nbpara
       goto 10000

5002   continue
       if(debug)print*,'decoration line'
       chxcom=ctrait
       goto 50020

c      on fait la creation pour toutes les types de decorations
50020  continue       
      if(debug)print*,'decoration numero',adr_decor,' fmark=',fmark
     +         ,' chxcom=',chxcom,' ptstk=',ptstk,' nbpara=',nbpara
      ptstk=ptstk-nbpara
50025 continue
c     compte le nombre de decorations et recherche celle ayant
c        le bon numero: adr_decor
      adrc=adcomm(fmark)
      k=0     ! compteur de decorations
      prec=0  ! precedant de adrc
50023 continue
      if(adrc.gt.0)then
        k=k+1       !  compte le nombre de decorations
        prec=adrc
        if(k.eq.adr_decor)then
          goto 50024     ! on a retrouve la decoration de bon numero
        else
          adrc=lkcomm(adrc)
          goto 50023
        endif
      endif     
c     on alloue une decoration
      adrc=frcomm       ! prend une decoration dans la free liste
      if(adrc.le.0)then
        print*,'ERREUR: CREER DECORATION: PLUS DE PLACE LIBRE!'
        print*,'adr_decor=',adr_decor
        call dring
        goto 10000
      endif
      frcomm=lkcomm(frcomm)       ! alloue un decoration
      lkcomm(adrc)=0              ! mark fin de liste
      chcomm(adrc)=vide           ! decoration vide
c     on la chaine sur la fenetre , a la fin de la liste
      if(prec.ne.0)then
        lkcomm(prec)=adrc
      else
        adcomm(fmark)=adrc
      endif
      goto 50025  ! on re-essai
50024 continue
      chcomm(adrc)=chxcom   ! choix de la decoration
      if(tyccom(0).eq.0)then  ! % fenetre
        p1comm(1,adrc)=min(1.,max(0.,0.01*p1com(1)))
        p1comm(2,adrc)=min(1.,max(0.,0.01*p1com(2)))
        p1comm(3,adrc)=min(1.,max(0.,0.01*p1com(3)))
      else                 ! util
        p1comm(1,adrc)=p1com(1)
        p1comm(2,adrc)=p1com(2)
        p1comm(3,adrc)=p1com(3)
      endif
      if(tyccom(1).eq.0)then ! % fenetre
        p2comm(1,adrc)=min(1.,max(0.,0.01*p2com(1)))
        p2comm(2,adrc)=min(1.,max(0.,0.01*p2com(2)))
        p2comm(3,adrc)=min(1.,max(0.,0.01*p2com(3)))
      else                ! util 
        p2comm(1,adrc)=p2com(1)
        p2comm(2,adrc)=p2com(2)
        p2comm(3,adrc)=p2com(3)
      endif
      szcomm(adrc)=sizcom
      ctcomm(1,adrc)=ctxcom
      ctcomm(2,adrc)=ctycom
      sscomm(adrc)=pi*angcom/180. 
      cocomm(1,adrc)=coucom(1)
      cocomm(2,adrc)=coucom(2)
      cocomm(3,adrc)=coucom(3)
      do j=1,3     ! extrema graduation axes
        gdcomm(1,j,adrc)=grdcom(1,j)
        gdcomm(2,j,adrc)=grdcom(2,j)
      enddo
      tycomm(adrc)=typcom
      thcomm(adrc)=thicom
      tccomm(0,adrc)=tyccom(0) ! type des coordonnees 0=% fenetre  1=util
      tccomm(1,adrc)=tyccom(1) ! type des coordonnees 0=% fenetre  1=util
      if(debug)then
        print*,'  CREER decoration a l''adresse',adrc,' fmark=',fmark
        print*,'  decoration de type:',chcomm(adrc)
        if(tccomm(0,adrc).eq.1)print*,'   coord en unitee utilisateur'
        print*,'  decoration en p1=',p1comm(1,adrc),p1comm(2,adrc)
     +                              ,p1comm(3,adrc)
        if(tccomm(1,adrc).eq.1)print*,'   coord en unitee utilisateur'
        print*,'  decoration en p2=',p2comm(1,adrc),p2comm(2,adrc)
     +                              ,p2comm(3,adrc)
        print*,'  sizcom=',sizcom,' ctxcom=',ctxcom,' ctycom=%',ctycom
        print*,'  angcom=',angcom,' coucom=',coucom,' typcom=%',typcom
        print*,'  thicom=',thicom
        print*,'  gdcomm:'
        do i=1,3
           print*,'    ',i,' gdcomm =',gdcomm(1,i,adrc),gdcomm(2,i,adrc)
        enddo
      endif
      if(chcomm(adrc).eq.ctext)then
        lcomm(adrc)=ltxt_decor
        comm(adrc)(1:lcomm(adrc))=txt_decor(1:lcomm(adrc))
        if(debug)print*,'  TEXT_DECOR "',txt_decor(1:lcomm(adrc)),'"'
      elseif(chcomm(adrc).eq.ctrait)then
      elseif(chcomm(adrc).eq.ccad
     +   .or.chcomm(adrc).eq.ciso
     +   .or.chcomm(adrc).eq.caxe
     + )then
        if(p2comm(1,adrc).lt.p1comm(1,adrc))then
          dx=p2comm(1,adrc)
          p2comm(1,adrc)=p1comm(1,adrc)
          p1comm(1,adrc)=dx
        endif
        if(p2comm(2,adrc).lt.p1comm(2,adrc))then
          dx=p2comm(2,adrc)
          p2comm(2,adrc)=p1comm(2,adrc)
          p1comm(2,adrc)=dx
        endif
        if(p2comm(3,adrc).lt.p1comm(3,adrc))then
          dx=p2comm(3,adrc)
          p2comm(3,adrc)=p1comm(3,adrc)
          p1comm(3,adrc)=dx
        endif
      endif
      cpxy=0
      contexte=vide
      chxcom=vide
      goto 10000

5003  continue
      if(debug)print*,'from',contexte
      if(contexte.eq.isovaleurs)then
        vmiso(fmark)=rstack(ptstk)
        dv=(vmaso(fmark)-vmiso(fmark))/(nbvals(fmark)-1)
        do i=1,nbvals(fmark)
          valbas(i,fmark)=vmiso(fmark)+(i-1)*dv
          raibas(i,fmark)=1. ! raison de 1. 
          denbas(i,fmark)=1./(nbvals(fmark)-1)
        enddo
        call ctrl_iso
        call qcoiso(fmark)
      elseif(contexte.eq.decoration)then
        do i=1,min(nbpara,3)
          p1com(i)=rstack(ptstk-nbpara+i)
          p2com(i)=p1com(i)
        enddo
        if(ctypc)then ! util
          tyccom(0)=1 
          if(debug)print*,'decorations from util ',p1com
        else         ! % fenetre
          tyccom(0)=0
          if(debug)print*,'decorations from ',p1com
        endif
        ctypc=.false.
      else   ! fonction
        p1com(1)=rstack(ptstk-1)
        p1com(2)=rstack(ptstk)
        p2com(1)=rstack(ptstk-1)
        p2com(2)=rstack(ptstk)
        if(debug)print*,'fonction from ',p1com(1),p1com(2)
      endif
       ptstk=ptstk-nbpara
       goto 10000

5004   continue
       if(debug)print*,'to',contexte
      if(contexte.eq.isovaleurs)then
        vmaso(fmark)=rstack(ptstk)
        dv=(vmaso(fmark)-vmiso(fmark))/(nbvals(fmark)-1)
        do i=1,nbvals(fmark)
          valbas(i,fmark)=vmiso(fmark)+(i-1)*dv
          raibas(i,fmark)=1. ! raison de 1. 
          denbas(i,fmark)=1./(nbvals(fmark)-1)
        enddo
        call ctrl_iso
        call qcoiso(fmark)
      else if(contexte.eq.decoration)then 
        do i=1,min(nbpara,3)
          p2com(i)=rstack(ptstk-nbpara+i)
        enddo
        if(ctypc)then ! util
          tyccom(1)=1
          if(debug)print*,'decorations to util ',p2com(1),p2com(2)
        else         ! % fenetre
          tyccom(1)=0
          if(debug)print*,'decorations to ',p2com(1),p2com(2)
        endif
        ctypc=.false.
      else !   fonctions
        p2com(1)=rstack(ptstk-1)
        p2com(2)=rstack(ptstk)
        if(debug)print*,'fonction to ',p2com(1),p2com(2)
      endif
       ptstk=ptstk-nbpara
       goto 10000

5005   continue  ! box
       if(contexte.eq.comment_voir)then
         if(debug)print*,'how2look  box ',stack(ptstk)
         if(stack(ptstk).eq.0)then
           surnd(fmark)=.false.
         else
           surnd(fmark)=.true.
         endif
         ptstk=ptstk-nbpara
         goto 10000
       elseif(contexte.eq.decoration)then
         if(debug)print*,'decorations  box'
         chxcom=ccad
         goto 50020
       endif

5006   continue
       if(debug)print*,'decoration axe'
       chxcom=caxe
       goto 50020

5007   continue
       if(debug)print*,'dimension'
       dimf=stack(ptstk)
       if(debug)print*,' dim=',dimf
       ptstk=ptstk-nbpara
       goto 10000

5008   continue
       if(debug)print*,'curve'
       choixf=courbe_fonc
       ptstk=ptstk-nbpara
       goto 10000

5009   continue
       if(debug)print*,'surface',contexte,isovaleurs
       if(contexte.eq.isovaleurs)then
         sviso(fmark)=surfaces_iso 
         call qcoiso(fmark) 
       else
         choixf=surface_fonc
       endif
       ptstk=ptstk-nbpara
       goto 10000

5010   continue
       if(debug)print*,'cartesienne'
       typf=cartesienne_fonc
       ptstk=ptstk-nbpara
       goto 10000

5011   continue
       if(debug)print*,'spherical'
       typf=spherique_fonc
       ptstk=ptstk-nbpara
       goto 10000

5012   continue
       if(debug)print*,'cylindrical'
       ptstk=ptstk-nbpara
       typf=cylindrique_fonc
       goto 10000

5013   continue
       if(debug)print*,'step'
       p3com(1)=rstack(ptstk-1)
       p3com(2)=rstack(ptstk)
       if(debug)print*,'step ',p3com(1),p3com(2)
       ptstk=ptstk-nbpara
       goto 10000

5014   continue
       if(debug)print*,'normal'
      call modif_menus(ptbut,.true.,.false.) ! modif du flag  ecran normal/ plein ecran 
      call afiche(0)
       ptstk=ptstk-nbpara
       goto 10000

5015   continue
       if(debug)print*,'hard_copy'
       call hardcopy(outfil,1)    ! hard-copy sur laser
       ptstk=ptstk-nbpara
       goto 10000

5016   continue
       if(debug)print*,'soft_copy'
       if(nbpara.ne.0)then
         call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,buf,lbuf)
         call soft_copy(1,buf(1:lbuf))
       endif
       ptstk=ptstk-nbpara
       goto 10000

5017   continue
       if(debug)print*,'refresh'
       if(nbpara.eq.1)then
         if(motcle(stack(ptstk-nbpara+1),l).eq.'screen')then
           if(debug)print*,'     refresh screen'
           call afiche(0)  ! refraichi l'ecran
         endif
       else
         if(debug)print*,'     refresh '
         call drwfen(fmark)
         call afffen(fmark)
         call savfen(1) ! sauve la fenetre marquee         
        endif
       ptstk=ptstk-nbpara
       goto 10000

5018  continue
      if(debug)print*,'make'
      cofsol=1.
      echsol=0
      ordre=0
      iparam=1
50181 continue
      buf=motcle(stack(ptstk-nbpara+iparam),l)
      if(debug)then
        print*,' buf="',buf(1:4),'"'
        print*,' iparam=',iparam,' cofsol=',cofsol,' echsol=',echsol
      endif
      if(buf.eq.'coef')then
        iparam=iparam+1
        cofsol=rstack(ptstk-nbpara+iparam)
        iparam=iparam+1
        goto 50181
      elseif(buf.eq.'scale')then
        iparam=iparam+1
        echsol=rstack(ptstk-nbpara+iparam)
        iparam=iparam+1
        goto 50181
      elseif(buf.eq.'hloc')then
        ordre=1
        iparam=iparam+1
        goto 50181
      elseif(buf.eq.'qual')then
        ordre=2
        iparam=iparam+1
        goto 50181
      elseif(buf.eq.'surf')then
        ordre=3
        iparam=iparam+1
        goto 50181
      elseif(buf.eq.'refs')then
        ordre=5
        iparam=iparam+1
        goto 50181
      elseif(buf.eq.'refe')then
        ordre=6
        iparam=iparam+1
        goto 50181
      endif
      call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,xbuf,lxbuf,nbxbuf,1,iparam,xpto,typag)
       do i=1,nbxbuf
         chaine1(1:12)=dimc//','//stypcle//','//typcle//','
         l1=lxbuf(i)
         chaine1(13:)=xbuf(i)(1:l1)
         l1=l1+12
       enddo
       if(debug)then
         print*,' topo chaine1="',chaine1(1:l1),'"'
         print*,' iparam=',iparam,' nbpara=',nbpara,' ordre=',ordre
       endif
       pstktx=1
       stktxt(pstktx)=chaine1(1:l1)
       lstktx(pstktx)=l1
       if(ordre.eq.3)then  ! cas de  'surf'
         crnbso=1
         iparam=iparam+1
         call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,xbuf,lxbuf,nbxbuf,1,iparam,xpto,typag)
         do i=1,nbxbuf
           chaine1(1:12)=dimc//','//stypcle//','//typcle//','
           l1=lxbuf(i)
           chaine1(13:)=xbuf(i)(1:l1)
           l1=l1+12
         enddo
         if(debug)then
           print*,' solut chaine1="',chaine1(1:l1),'"'
           print*,' iparam=',iparam,' nbpara=',nbpara,' ordre=',ordre
         endif
         pstktx=pstktx+1
         stktxt(pstktx)=chaine1(1:l1)
         lstktx(pstktx)=l1
       endif
       call solution(0,cofsol,echsol) 
       call solution(ordre,cofsol,echsol) 
       pstktx=0
       ptstk=ptstk-nbpara
       goto 10000

5019   continue
       if(debug)print*,'previous'
      call resfen(-1)  ! restaure la fenetre precedente ==> fenetre marquee
c     mise a jour des curseur de visu3d
      call ini_visu3d(1)
c     re-affichage de la fenetre marquee 
      call drwfen(fmark)
      call afffen(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5020   continue
       if(debug)print*,'next'
      call resfen(1)  ! restaure la fenetre suivante ==> fenetre marquee
c     mise a jour des curseur de visu3d
      call ini_visu3d(1)
c     re-affichage de la fenetre marquee 
      call drwfen(fmark)
      call afffen(fmark)
       ptstk=ptstk-nbpara
       goto 10000

5021   continue
       if(debug)print*,'exec'
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,buf,j)
       print*,'  exec:  j=',j,' deb1=',deb1,' fin1=',fin1
       if(j.gt.0)then
         print*,'  exec:  "',buf(1:j),'"'
         call exec(buf(1:j))
       endif 
       ptstk=ptstk-nbpara
       goto 10000

5022   continue
       if(debug)print*,'stereo'
      if(stack(ptstk).ne.vrais)then
        stere=.false.
        i=stereo(stere,ecart)
      else
        stere=.true.
        i=stereo(stere,ecart)
        if(i.ne.0)then
          print*,'Vous n''avez PAS DE STEREO'
          call dring
          stere=.false.
          ptstk=ptstk-nbpara
          goto 10000
        elseif(alpha(fmark).eq.0.)then
          print*,'Pour voir en mode STEREO'
          print*,'il faut un angle de regard > 0 !.'
          print*,'Ce n''est pas le cas, donc PAS DE STEREO.'
          stere=.false.
          call dring
          ptstk=ptstk-nbpara
          goto 10000
        endif
      endif  
c     efface l'ecran en noir
       call cleare(ptecran) 
       ptstk=ptstk-nbpara
       goto 10000

5023   continue
       if(debug)print*,'zoom+'
      ptf=stack(ptstk-nbpara+1)
      call getfen(ptf,lev)
      if(lev.le.0)then
        print*,'ZOOM+:ERREUR: La fenetre numero',ptf,' n''existe pas'
        ptstk=ptstk-nbpara
        goto 10000
      endif
       x1=rstack(ptstk-nbpara+2)
       y1=rstack(ptstk-nbpara+3)
       x2=rstack(ptstk-nbpara+4)
       y2=rstack(ptstk-nbpara+5)
       if(.not.ctypc)then ! coordonnees en % fenetre
         x1=min(1.,max(0.,0.01*x1))    !  % de la fenetre 
         y1=min(1.,max(0.,0.01*y1))    !  % de la fenetre 
         x2=min(1.,max(0.,0.01*x2))    !  % de la fenetre 
         y2=min(1.,max(0.,0.01*y2))    !  % de la fenetre 
       endif
       if(debug)then
          if(ctypc)then
            print*,'ZOOM+ sur fenetre:',ptf,' coordonnees utilisateur'
          else
            print*,'ZOOM+ sur fenetre:',ptf
          endif
          print*,'ZOOM+ avec p1=',x1,y1,' p2=',x2,y2
       endif
       call getzop('+',ctypc,ptf,x1,y1,x2,y2)
       ctypc=.false.
       ptstk=ptstk-nbpara
       goto 10000

5024   continue
       if(debug)print*,'zoom-'
      ptf=stack(ptstk-nbpara+1)
      call getfen(ptf,lev)
      if(lev.le.0)then
        print*,'ZOOM-:ERREUR: La fenetre numero',ptf,' n''existe pas'
        ptstk=ptstk-nbpara
        goto 10000
      endif
       x1=rstack(ptstk-nbpara+2)
       y1=rstack(ptstk-nbpara+3)
       x2=rstack(ptstk-nbpara+4)
       y2=rstack(ptstk-nbpara+5)
       if(.not.ctypc)then ! coordonnees en % fenetre
         x1=min(1.,max(0.,0.01*x1))    !  % de la fenetre 
         y1=min(1.,max(0.,0.01*y1))    !  % de la fenetre 
         x2=min(1.,max(0.,0.01*x2))    !  % de la fenetre 
         y2=min(1.,max(0.,0.01*y2))    !  % de la fenetre 
       endif
       if(debug)then
          if(ctypc)then
            print*,'ZOOM- sur fenetre:',ptf,' coordonnees utilisateur'
          else
            print*,'ZOOM- sur fenetre:',ptf
          endif
          print*,'ZOOM- avec p1=',x1,y1,' p2=',x2,y2
       endif
       call getzop('-',ctypc,ptf,x1,y1,x2,y2)
       ctypc=.false.
       ptstk=ptstk-nbpara
       goto 10000

5025   continue
       if(debug)print*,'list_obj'
       svfil=outfil
       outfil=0
       call lister_obj(outfil)  ! liste des fichiers deja dans la fenetre 
       outfil=svfil     
       ptstk=ptstk-nbpara
       goto 10000

5026   continue
       if(debug)print*,'boutons'
       call modif_menus(ptbut,.false.,.true.) ! modif du flag de gestion boutons/touches 
       ptstk=ptstk-nbpara
       goto 10000

5027   continue
       if(debug)print*,'pop',stack(ptstk-nbpara+1)
       ptf=stack(ptstk-nbpara+1)
       call getfen(ptf,lev)
      if(lev.le.0)then
        print*,'POP:ERREUR: La fenetre numero',ptf,' n''existe pas'
        ptstk=ptstk-nbpara
        goto 10000
      elseif(nlev.eq.0)then
        print*,'POP: Vous n''avez pas montre une fenetre!'
        ptstk=ptstk-nbpara
        goto 10000
      endif
       call pop_fen(.false.)  ! pop seulement, pas de marquage  
       ptstk=ptstk-nbpara
       goto 10000

5028   continue
      if(debug)print*,'mark',stack(ptstk-nbpara+1)
      ptf=stack(ptstk-nbpara+1)
      call getfen(ptf,lev)
      if(lev.le.0)then
        print*,'MARK:ERREUR: La fenetre numero',ptf,' n''existe pas'
        ptstk=ptstk-nbpara
        goto 10000
      elseif(nlev.eq.0)then
        print*,'MARK: Vous n''avez pas montre une fenetre!'
        ptstk=ptstk-nbpara
        goto 10000
      endif
       call mark_fen(.false.,ptf) ! marquage seulement 
       ptstk=ptstk-nbpara
       goto 10000

5029   continue
       if(debug)print*,'shell'
       pxy=0
       x1=min(1.,max(0.,0.01*rstack(ptstk-nbpara+2)))    !  % de l'ecran 
       y1=min(1.,max(0.,0.01*rstack(ptstk-nbpara+3)))    !  % de l'ecran 
       x2=min(1.,max(0.,0.01*rstack(ptstk-nbpara+4)))    !  % de l'ecran 
       y2=min(1.,max(0.,0.01*rstack(ptstk-nbpara+5)))    !  % de l'ecran 
       call creer_fen(stack(ptstk-nbpara+1),x1,y1,x2,y2)
       ptstk=ptstk-nbpara
       goto 10000

5030   continue
       if(debug)print*,'exit'
      ptf=stack(ptstk-nbpara+1)
      call getfen(ptf,lev)
      if(lev.le.0)then
        print*,'EXIT:ERREUR: La fenetre numero',ptf,' n''existe pas'
        ptstk=ptstk-nbpara
        goto 10000
      elseif(nlev.eq.0)then
        print*,'EXIT: Vous n''avez pas montre une fenetre!'
        ptstk=ptstk-nbpara
        goto 10000
      endif
       call exit_fen(ptf)
       ptstk=ptstk-nbpara
       goto 10000

5031   continue
       if(debug)print*,'grow'
      ptf=stack(ptstk-nbpara+1)
      call getfen(ptf,lev)
      if(lev.le.0)then
        print*,'GROW:ERREUR: La fenetre numero',ptf,' n''existe pas'
        ptstk=ptstk-nbpara
        goto 10000
      elseif(nlev.eq.0)then
        print*,'GROW: Vous n''avez pas montre une fenetre!'
        ptstk=ptstk-nbpara
        goto 10000
      endif
       pxy=0
       x1=min(1.,max(0.,0.01*rstack(ptstk-nbpara+2)))    !  % de l'ecran 
       y1=min(1.,max(0.,0.01*rstack(ptstk-nbpara+3)))    !  % de l'ecran 
       x2=min(1.,max(0.,0.01*rstack(ptstk-nbpara+4)))    !  % de l'ecran 
       y2=min(1.,max(0.,0.01*rstack(ptstk-nbpara+5)))    !  % de l'ecran 
       call facf(f(1,ptf))
       call creer_fen(ptf,x1,y1,x2,y2)
       ptstk=ptstk-nbpara
       goto 10000

5032   continue
       if(debug)print*,'     readg'
       chaine1=motcle(stack(ptstk-nbpara+1),l1)
       l1=4
       if(chaine1.eq.'bb  ')then
         chaine1='sd_b'
       elseif(chaine1(1:4).eq.'fonc')then
         chaine1='fonc'
       endif
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,chaine2,l2)
       if(debug)then
         print*,'     typ_obj="',chaine1(1:l1),'"'
         print*,'     nom_obj="',chaine2(1:l2),'"'
       endif
       pto=lire_obj(chaine1,chaine2)
c       call lister_obj(outfil)  ! liste des fichiers deja dans la fenetre 
       ptstk=ptstk-nbpara
       goto 10000

5033   continue
c      graduation
      if(debug)print*,'graduation   PTSTK=',ptstk,nbpara
       do i=1,3
         grdcom(1,i)=min(rstack(ptstk-nbpara+2*(i-1)+1)
     +                  ,rstack(ptstk-nbpara+2*(i-1)+2) )
         grdcom(2,i)=max(rstack(ptstk-nbpara+2*(i-1)+1)
     +                  ,rstack(ptstk-nbpara+2*(i-1)+2) )
       enddo
       if(debug)then
         do i=1,3
           print*,i,'    grdcom=',grdcom(1,i),grdcom(2,i)
         enddo
       endif
       ptstk=ptstk-nbpara
       goto 10000

5034   continue
c     sub_domains    
       k=size_liste  ! la liste des domains est dans size_liste [add_liste]
       do i=1,k
         filtref(i,fmark)=xm(tete_liste+i)
       enddo
       if(tete_liste.gt.0) call aldydl(m,tete_liste)
       tete_liste=0
       size_liste=0
       if(k.eq.0)then
         k=k+1
         filtref(k,fmark)=tous
         ptstk=ptstk-nbpara
         goto 10000
       endif
       call heapi(filtref(1,fmark),k)
c      supression des doubles
       j=0
       do i=2,k
         filtref(i-j,fmark)=filtref(i,fmark)
         if(filtref(i-j-1,fmark).eq.filtref(i-j,fmark))then
           j=j+1
         endif
       enddo
       k=k-j
c      supression de ceux qui ne sont pas  dans la liste des sous domaines
       j=0
       call  xtrefe(tab,j)
       l=0
       do i=1,k
         filtref(i-l,fmark)=filtref(i,fmark)
         i3=0
         do i1=1,min(j,maxref)
           if(filtref(i,fmark).eq.tab(i1))then
             i3=1
           endif
         enddo
         if(i3.eq.0) l=l+1
       enddo
       k=k-L
       if(k.eq.0)then
         k=k+1
         filtref(k,fmark)=tous
       endif
       if(k.lt.maxref)then
         k=k+1
         filtref(k,fmark)=fin
       endif    
       if(debug)then
          print*,'filtref=',(filtref(i,fmark),i=1,k)
       endif
c       call inivsd
       ptstk=ptstk-nbpara
       goto 10000

5035   continue
c      writeg
       iparam=1
       if(debug)then
         print*,'WRITEG.......nbpara=',nbpara,' iparam',iparam
       endif
       typag=topologie
       dimc='3'
       stypcle='topo'
       typcle='msh3'
       do while(typstk(ptstk-nbpara+iparam) .ne. chaine)
         buf='                '
         buf=motcle(stack(ptstk-nbpara+iparam),L)
         if(debug)then
           print*,' buf="',buf(1:l),'" iparam',iparam
         endif
         iparam=iparam+1
         if( buf.eq.'msh2'
     +   .or.buf.eq.'msh3'
     +   .or.buf.eq.'mesh'
     +   .or.buf.eq.'emc2'
     +   .or.buf.eq.'nopo'
     +   .or.buf(1:4).eq.'fonc')then
           typcle=buf
           stypcle='topo'
           if(typcle.eq.'fonc')then
             typcle='fonc'
           elseif(typcle.eq.'emc2')then
             dimc='2'
           endif
         elseif(buf.eq.'D1')then
           dimc='1'
         elseif(buf.eq.'D2')then
           dimc='2'
         elseif(buf.eq.'D3')then
           dimc='3'
         else
           print*,'OPTION INCONNUE?... ',buf
         endif
       enddo
c      recupere le nom a lire
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr
     +               ,ptstk-nbpara+iparam
     +               ,indir,deb1,fin1,chaine1,l1)
       if(debug)then
         print*,' TOPOLOGIE "',
     +        DIMC//','//STYPCLE//','//TYPCLE//','//chaine1(1:l1),'"'
         print*,'     iparam=',iparam,' nbpara=',nbpara
       endif
       iparam=iparam+1

c      recupere skin ou type de sortie
       skin=.false.
50351  continue
       buf=motcle(stack(ptstk-nbpara+iparam),l)
       if(debug)then
         print*,' buf="',buf(1:l),'" iparam',iparam
     +         ,' stack',stack(ptstk-nbpara+iparam)
       endif
       iparam=iparam+1
       if(buf.eq.'skin')then
         skin=.true.
         goto  50351
       endif 

c      ici dans buf on a le type de sortie
       if(debug)then
         print*,' type_out  buf="',buf(1:l),'"'
       endif
c      recupere le nom de sortie
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr
     +               ,ptstk-nbpara+iparam
     +               ,indir,deb1,fin1,chaine2,l2)
       if(debug)then
         print*,'  fichier  ="',chaine2(1:l2),'"'
         print*,' iparam=',iparam,' nbpara=',nbpara
       endif
       call ecrire_visu(dimc,stypcle,typcle,chaine1(1:l1)
     +                   ,skin,buf(1:l),chaine2(1:l2))
       ptstk=ptstk-nbpara
       goto 10000

5036   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5037   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5038   continue
       if(debug)print*,'     destroy'
      iparam=1
      call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,xbuf,lxbuf,nbxbuf,mxxpnd,iparam,xpto,typag)
       if(debug)print*,'              destroy nbxbuf',nbxbuf
       if(nbxbuf.eq.0)then
         if(typcle.eq.'all')then
           call det_objj('all')  ! destruction de tout
         endif
       endif
       do i=1,nbxbuf
         chaine1(1:12)=dimc//','//stypcle//','//typcle//','
         l1=lxbuf(i)
         chaine1(13:)=xbuf(i)(1:l1)
         l1=l1+12
         if(debug)print*,'              destroy typcle "',typcle,'"'
         if(typcle.eq.'all')then
c          destruction de tout
           call det_objj('all')  ! destruction de tout
         else
           call det_objj(chaine1(1:l1))  ! destruction de l'objet
c          call lister_obj(outfil)  ! liste des fichiers deja dans la fenetre 
         endif        
       enddo
       pstktx=0
       ptstk=ptstk-nbpara
       goto 10000

5039   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5040   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5041   continue
       if(debug)print*,'decoration iso'
       chxcom=ciso
       goto 50020

5042   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5043   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5044   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5045   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5046   continue
c      LIBRE
       ptstk=ptstk-nbpara
       goto 10000

5047   continue
       if(debug)print*,'     look  fmark=',fmark
       iparam=1
       n=1
       if(typstk(ptstk-nbpara+iparam).eq.double)then
         n=dstack(ptstk-nbpara+iparam)
         n=max(min(n,maxocc),1)
         iparam=iparam+1
       endif
       call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,xbuf,lxbuf,nbxbuf,mxxpnd,iparam,xpto,typag)
       do i=1,nbxbuf
         if(xpto(i).gt.0)then
           chaine1(1:12)=dimc//','//stypcle//','//typcle//','
           l1=lxbuf(i)
           chaine1(13:)=xbuf(i)(1:l1)
           l1=l1+12
           chaine2='----------------------------'
           if(nbxbuf.eq.1)then
             call add_occ(fmark,chaine1(1:l1),chaine2(1:16),n)
           else
             call add_occ(fmark,chaine1(1:l1),chaine2(1:16),i)
           endif
         else
           print*,'ABANDON DE LOOK CAR OBJET INEXISTANT "'              #FR
c          print*,'WE LEAVE INSTRUCTION LOOK BECAUSE UNEXITANT OBJECT "'#GB
     +                 ,xbuf(i)(1:lxbuf(i)),'"'                   
           call dring
cx           call lister_obj(outfil)  ! liste des fichiers deja dans la fenetre 
         endif
       enddo
       pstktx=0
       ptstk=ptstk-nbpara
       goto 10000

5048   continue
       if(debug)print*,'     supress'
       iparam=1
       n=1
       if(typstk(ptstk-nbpara+iparam).eq.double)then
         n=dstack(ptstk-nbpara+iparam)
         n=max(min(n,maxocc),1)
         iparam=iparam+1
       endif
      call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,xbuf,lxbuf,nbxbuf,mxxpnd,iparam,xpto,typag)
       do i=1,nbxbuf
         chaine1(1:12)=dimc//','//stypcle//','//typcle//','
         l1=lxbuf(i)
         if(l1.gt.0)then
           chaine1(13:)=xbuf(i)(1:l1)
         endif
         l1=l1+12
         chaine2(1:)='----------------------------'
         if(typcle.eq.'all')then
c          supression de tout
           call det_occ(fmark,'all','all',n)  ! supression de tout
         else
           if(nbxbuf.eq.1)then
             call det_occ(fmark,chaine1(1:l1),chaine2(1:16),n)  ! supression de l'occurence
           else
             call det_occ(fmark,chaine1(1:l1),chaine2(1:16),i)  ! supression de l'occurence
           endif                   
c           call lister_obj(outfil)  ! liste des fichiers deja dans la fenetre 
         endif
       enddo
       pstktx=0
       ptstk=ptstk-nbpara
       goto 10000

5049   continue
c      color_edge
       rr=rstack(ptstk-nbpara+1)
       vv=rstack(ptstk-nbpara+2)
       bb=rstack(ptstk-nbpara+3)
       coltrt(fmark)=zfndtc(rr,vv,bb,r,v,b,nbcolo)
       ptstk=ptstk-nbpara
       goto 10000

5050   continue
       if(debug)print*,'how2look'
       contexte=comment_voir
       if(nbpara.gt.0)then
        ival=stack(ptstk)
        if(typtra(fmark).eq.numeros)then
          numtra(1,fmark)=-abs(ival)  ! en negatif pour le numero particulier
          print*,'HOW2LOOK:numero de noeud a voir=',abs(ival)
        elseif(typtra(fmark).eq.references)then
          numtra(2,fmark)=-abs(ival)  ! en negatif pour le numero particulier
          print*,'HOW2LOOK:numero de references a voir=',abs(ival)
        endif
       endif
       ptstk=ptstk-nbpara
       goto 10000

5051   continue
       if(debug)print*,'DECORATIONS numero',stack(ptstk)
       call colbut(ptecran,colfnd,coltxt)
       ptbcom=0
       pstktx=0
       cpxy=0
       chxcom=vide  ! sauf le type car il est deja initialise
       typcom=continue
       thicom=0.1
       sizcom=0.5
       angcom=0.
       ctxcom=0.
       ctycom=0.
       coucom(1)=1.
       coucom(2)=0.
       coucom(3)=0.
       do i=1,3   ! extrema graduations
         grdcom(1,i)=1.
         grdcom(2,i)=0.
       enddo
       p1com(1)=0.
       p1com(2)=0.
       p1com(3)=0.
       p2com(1)=0.
       p2com(2)=0.
       p2com(3)=0.
       tyccom(0)=0   ! % fenetre
       tyccom(1)=0
       ctypc=.false.  ! % fenetre
       contexte=decoration
       adr_decor=max(1,min(mxcomm,stack(ptstk)))
       ptstk=ptstk-nbpara
       goto 10000

5052   continue
       if(debug)print*,'def_cut'
       contexte=coupe
       cutbd(fmark)=coupe
       ptstk=ptstk-nbpara
       goto 10000

5053   continue
c      functions
       if(debug)print*,'functions lnamf=',lnamf
       contexte=fonctions
       pto=find_obj(namf(1:lnamf),'fonc',topologie,dimf)
       if(pto.gt.0)then
         print*,'FONCTION:L''objet "'//namf(1:lnamf)
     +         //'" est deja present.'
         print*,'Avec comme type: "FONC"'
         call dring
         ptstk=ptstk-nbpara
         goto 10000
       endif
       ptofon=get_obj()   ! demande une place de libre dans l'ensemble des objets 
       do i=1,2
         minp(i)=p1com(i)
         maxp(i)=p2com(i)
         stepp(i)=p3com(i)
       enddo
        pto=ptofon
        print*,'creation en ',ptofon,'  "',namf(1:lnamf),'"'
        print*,'min=',minp
        print*,'max=',maxp
        print*,'step=',stepp
        if(pto.le.0)then
          print*,'FONCTION:ERREUR:Trop de noms crees. Abandon'
          call dring
          ptstk=ptstk-nbpara
          goto 10000
        endif
        lnamobj(pto)=lnamf
        namobj(pto)(1:lnamf)=namf(1:lnamf)       ! nom de l'objet 
        print*,namf(1:lnamf)
        dimobj(pto)=dimf                 ! dimension de l'objet 
        typage(pto)=topologie
        typobj(pto)='fonc'
        ns=3   ! nombre de sommets par element
        nf=0   ! nombre de faces par element
        na=3   ! nombre d'aretes par element
        if(dimf.eq.2)then
          extrem(1,3,pto)=0.
          extrem(2,3,pto)=0.
          if(choixf.eq.courbe_fonc)then
            ns=2
            na=1
            nbsobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))+1
            nbeobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))
          endif
        else
          if(choixf.eq.courbe_fonc)then
            ns=2
            na=1
            nbsobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))+1
            nbeobj(pto)=abs(maxp(1)-minp(1))/abs(stepp(1))
          else  ! surface 
            nbsobj(pto)=int(abs(maxp(1)-minp(1))/abs(stepp(1))+1)
     +                 *int(abs(maxp(2)-minp(2))/abs(stepp(2))+1)
            nbeobj(pto)=2*int(abs(maxp(1)-minp(1))/abs(stepp(1)))
     +                   *int(abs(maxp(2)-minp(2))/abs(stepp(2)))
          endif
        endif
c       allocation 
        call alloc_obj(pto,status)
          if(status.ne.0)goto 20000
        call aldyalc(m,nbsobj(pto),adr1,'ygrun adr1 functions')      ! tableau de travail 1 
          if(adr1.le.0)goto 20000 ! tableau de travail 
        do i=1,nbeobj(pto)
          m(adnume(pto)+i-1)=0
        enddo
        do i=1,nbsobj(pto)
          m(adnum(pto)+i-1)=0
        enddo
        call gen_fonc(dimobj(pto),pto,nbsobj(pto),nbeobj(pto)
     + ,m(adtyp(pto)),m(adsom(pto)),m(adflg(pto)),m(adcoor(pto))
     + ,m(adr1),status,adcoor(pto)
     + ,m(advoi(pto)),m(adrefe(pto)),m(adreff(pto)),m(adrefs(pto)) )
        call aldydl(m,adr1)
        if(status.ne.0)then
          print*,'FONCTION:ERREUR dans generation fonction'
          goto 20000
        endif
        if(ptofon.gt.0)then
          tyfobj(ptofon)=typf
          chfobj(ptofon)=choixf
          lnamobj(ptofon)=lnamf
          namobj(ptofon)=namf(1:lnamf)
          do k=1,3
            leqobj(k,ptofon)=lequa(k)
            equobj(k,ptofon)=equa(k)
          enddo
          do k=1,2
            mipobj(k,ptofon) =minp(k)
            mapobj(k,ptofon) =maxp(k)
            stpobj(k,ptofon)=stepp(k)
          enddo
          dimobj(ptofon)=dimf
        endif
        do k=1,3
          lequa(k)=0
        enddo
        ptstk=ptstk-nbpara
        goto 10000
20000 continue ! erreurs d'allocation 
      print*,'FONCTION A DETECTE UNE ERREUR D''ALLOCATION:'
      print*,'ON DESALOUE'
      call dring
      lnamobj(pto)=0
      call de_alloc(pto)
      if(adr1.gt.0)call aldydl(m,adr1)
      call aldyimc(m)    ! etat du super tableau 
       ptstk=ptstk-nbpara
       goto 10000

5054   continue
       if(debug)print*,'visu3d'
       contexte=visu3d
       ptstk=ptstk-nbpara
       goto 10000

5055   continue
       if(debug)print*,'pvu'
       do k=1,3
         pvu(k,fmark)=rstack(ptstk-nbpara+k)
       enddo
       ptstk=ptstk-nbpara
       goto 10000

5056   continue
       if(debug)print*,'obsxyz'
       do k=1,3
         pobs(k,fmark)=rstack(ptstk-nbpara+k)
       enddo
       ptstk=ptstk-nbpara
       goto 10000

5057   continue
       if(debug)print*,'longitude',rstack(ptstk),rstack(ptstk)*pi/180.
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      obsph(1)=rstack(ptstk)*pi/180.
      call sphcar(obsph,pvu(1,fmark),pobs(1,fmark),verti(fmark))   ! spherique ==>cartesienne 
       ptstk=ptstk-nbpara
       goto 10000

5058   continue
       if(debug)print*,'latitude',rstack(ptstk),rstack(ptstk)*pi/180.
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      obsph(2)=rstack(ptstk)*pi/180.
      call sphcar(obsph,pvu(1,fmark),pobs(1,fmark),verti(fmark))   ! spherique ==>cartesienne 
       ptstk=ptstk-nbpara
       goto 10000

5059   continue
       if(debug)print*,'distance',rstack(ptstk)
      call carsph(pobs(1,fmark),pvu(1,fmark),obsph,verti(fmark))   ! cartesiennes ==> spheriques
      obsph(3)=max(rstack(ptstk),1.e-8)   ! distance toujours >0
      call sphcar(obsph,pvu(1,fmark),pobs(1,fmark),verti(fmark))   ! spherique ==>cartesienne 
       ptstk=ptstk-nbpara
       goto 10000

5060   continue
       if(debug)print*,'verticale'
       verti(fmark)=abs(stack(ptstk)) 
       ptstk=ptstk-nbpara
       goto 10000

5061   continue
       if(debug)print*,'aperture',rstack(ptstk),rstack(ptstk)*pi/180.
        alpha(fmark)=rstack(ptstk)*pi/180.
        if(alpha(fmark).eq.0.)then
          call nopers(.true.)
          call auto_fmark(2)
          ptstk=ptstk-nbpara
          goto 10000
        else
          call nopers(.false.)
        endif
       ptstk=ptstk-nbpara
       goto 10000

5062   continue
       if(debug)print*,'auto'
       call auto_fmark(0) 
       ptstk=ptstk-nbpara
       goto 10000

5063   continue
       if(debug)print*,'isovalue   fmark=',fmark
       contexte=isovaleurs
       itrsdb(1,fmark)=isovaleurs
       call initbas(fmark,0)
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5064   continue
       if(debug)print*,'standard'
       spciso=standard_iso 
       call initbas(fmark,0)
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5065   continue
       if(debug)print*,'thermic'
       spciso=thermique_iso 
       call initbas(fmark,0)
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5066   continue
       if(debug)print*,'full'
       spciso=maxi_iso
       call initbas(fmark,0)
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5067   continue
       if(debug)print*,'bw'
       spciso=noir_blanc_iso
       call initbas(fmark,0)
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5068   continue
       if(debug)print*,'rain_bow'
       spciso=arc_en_ciel_iso 
       call initbas(fmark,0)
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5069   continue
       if(debug)print*,'direct'
       call invbas 
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5070   continue
       if(debug)print*,'inverse'
       call invbas 
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5071   continue
      if(debug)print*,'     rvb'
       rvbiso(fmark)=rvb
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5072   continue
      if(debug)print*,'     hsl'
       rvbiso(fmark)=hsl
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5073   continue
       if(debug)print*,'filling'
       filiso(fmark)=remplies_iso 
       ptstk=ptstk-nbpara
       goto 10000

5074   continue
       if(debug)print*,'drawing'
       filiso(fmark)=traits_iso 
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5075   continue
      if(debug)then
        print*,'     copy',nbpara
      endif
      iparam=1
      call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,chaine1,l1,nbxbuf,1,iparam,pto,typag)
      iparam=iparam+1
c     buf = nom sur lequel on va copier
      call getchn(mem,sizmem,stack,mxstk,debstr,finstr
     +               ,ptstk-nbpara+iparam
     +               ,indir,deb1,fin1,buf,lbuf)
      if(iparam.lt.nbpara)then
c       on a defini D2 ou D3 
        iparam=iparam+1
        chaine2=motcle(stack(ptstk-nbpara+iparam),l)
      endif
       call copyg(dimc,stypcle,typcle,chaine1,l1
     +         ,pto,typag,buf,lbuf,chaine2(1:2))
       ptstk=ptstk-nbpara
       goto 10000

5076   continue
       if(debug)print*,'volume'
       sviso(fmark)=volumes_iso
cx       filiso(fmark)=traits_iso
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000

5077   continue
      if(debug)print*,'     draw_style',stack(ptstk)
      iival=stack(ptstk)
      if(contexte.eq.isovaleurs)then
        if(iival.eq.0)then
          drwiso(fmark)=continue
        elseif(iival.eq.1)then
          drwiso(fmark)=pointille
        elseif(iival.eq.2)then
          drwiso(fmark)=tirete
        elseif(iival.eq.3)then
          drwiso(fmark)=mixte
        elseif(iival.lt.0)then
          drwiso(fmark)=transparent
        else
          drwiso(fmark)=continue
        endif
        if(debug)print*,'     isovaleur draw_style',iival
      elseif(contexte.eq.deformee)then
        if(iival.eq.0)then
          drwdef(fmark)=continue
        elseif(iival.eq.1)then
          drwdef(fmark)=pointille
        elseif(iival.eq.2)then
          drwdef(fmark)=tirete
        elseif(iival.eq.3)then
          drwdef(fmark)=mixte
        elseif(iival.lt.0)then
          drwdef(fmark)=transparent
        else
          drwdef(fmark)=continue
        endif
        if(debug)print*,'     deformee draw_style',iival
      elseif(contexte.eq.vecteur)then
        if(iival.eq.0)then
          drwvct(fmark)=continue
        elseif(iival.eq.1)then
          drwvct(fmark)=pointille
        elseif(iival.eq.2)then
          drwvct(fmark)=tirete
        elseif(iival.eq.3)then
          drwvct(fmark)=mixte
        elseif(iival.lt.0)then
          drwvct(fmark)=transparent
        else
          drwvct(fmark)=continue
        endif
        if(debug)print*,'     vecteur draw_style',iival
      elseif(contexte.eq.tenseur)then
        if(iival.eq.0)then
          drwtsr(fmark)=continue
        elseif(iival.eq.1)then
          drwtsr(fmark)=pointille
        elseif(iival.eq.2)then
          drwtsr(fmark)=tirete
        elseif(iival.eq.3)then
          drwtsr(fmark)=mixte
        elseif(iival.lt.0)then
          drwtsr(fmark)=transparent
        if(debug)print*,'     tenseur draw_style',iival
        else
          drwtsr(fmark)=continue
        endif
      elseif(contexte.eq.decoration)then
        if(iival.eq.0)then
          typcom=continue
        elseif(iival.eq.1)then
          typcom=pointille
        elseif(iival.eq.2)then
          typcom=tirete
        elseif(iival.eq.3)then
          typcom=mixte
        elseif(iival.lt.0)then
          typcom=transparent
        else
          typcom=continue
        endif
        if(debug)print*,'     decoration draw_style',iival
      elseif(contexte.eq.comment_voir)then
        if(iival.eq.0)then
          drwtra(fmark)=continue
        elseif(iival.eq.1)then
          drwtra(fmark)=pointille
        elseif(iival.eq.2)then
          drwtra(fmark)=tirete
        elseif(iival.eq.3)then
          drwtra(fmark)=mixte
        elseif(iival.lt.0)then
          drwtra(fmark)=transparent
        else
          drwtra(fmark)=continue
        endif
        if(debug)print*,'     comment_voir draw_style',iival
      endif
       ptstk=ptstk-nbpara
       goto 10000

5078   continue
c     deformed
       contexte=deformee
       itrsdb(2,fmark)=deformee
       ptstk=ptstk-nbpara
       goto 10000

5079   continue
c     coef
      if(contexte.eq.isovaleurs)then
      elseif(contexte.eq.deformee)then
        cofdef(fmark)=rstack(ptstk)
      elseif(contexte.eq.vecteur)then
        cofvct(fmark)=rstack(ptstk)
      elseif(contexte.eq.tenseur)then
        coftsr(fmark)=rstack(ptstk)
      elseif(contexte.eq.decoration)then
      elseif(contexte.eq.comment_voir)then
      endif
       ptstk=ptstk-nbpara
       goto 10000

5080   continue
c     scale
      if(contexte.eq.isovaleurs)then
      elseif(contexte.eq.deformee)then
        echdef(fmark)=nint(rstack(ptstk))
      elseif(contexte.eq.vecteur)then
        echvct(fmark)=nint(rstack(ptstk))
      elseif(contexte.eq.tenseur)then
        echtsr(fmark)=nint(rstack(ptstk))
      elseif(contexte.eq.decoration)then
      elseif(contexte.eq.comment_voir)then
      endif
       ptstk=ptstk-nbpara
       goto 10000

5081   continue
c     vector
      contexte=vecteur
      itrsdb(2,fmark)=vecteur
       ptstk=ptstk-nbpara
       goto 10000

5082   continue
c     style  des vecteurs des tenseurs des deformees et des decorations
      if(debug)print*,'     style',stack(ptstk)
      iival=stack(ptstk)
      if(contexte.eq.isovaleurs)then
      elseif(contexte.eq.deformee)then
      elseif(contexte.eq.vecteur)then
        if(iival.eq.0)then
          typvct(fmark)=normale
        elseif(iival.eq.1)then
          typvct(fmark)=conique
        elseif(iival.eq.2)then
          typvct(fmark)=prismatique
        else
          typvct(fmark)=normale
        endif
      elseif(contexte.eq.tenseur)then
        if(iival.eq.0)then
          typtsr(fmark)=normale
        elseif(iival.eq.1)then
          typtsr(fmark)=conique
        elseif(iival.eq.2)then
          typtsr(fmark)=prismatique
        else
          typtsr(fmark)=normale
        endif
      elseif(contexte.eq.decoration)then
      elseif(contexte.eq.comment_voir)then
      endif
       ptstk=ptstk-nbpara
       goto 10000

5083   continue
c      integral_curve
       if(debug)print*,' integral curve stack='
     +     ,rstack(ptstk-nbpara+1),rstack(ptstk-nbpara+2)
      pskxyz=0
      pstktx=0 
      if(contexte.eq.isovaleurs)then
      elseif(contexte.eq.deformee)then
      elseif(contexte.eq.vecteur)then
        if(vnblgc(fmark).lt.maxlgc)then
          vnblgc(fmark)=vnblgc(fmark)+1
        else
          call instxt(outfil,'INTEGRAL CURVE VECTOR:Plus de place'      #FR
c         call instxt(outfil,'INTEGRAL CURVE VECTOR:No more room'       #GB
     +       //' pour memoriser les lignes de courant')                 #FR
c    +       //' to memorized stream lines')                            #GB
          call afftxt(outfil)
          call dring
        endif
        do i=1,dimfen(fmark)
          vlgcur(i,vnblgc(fmark),fmark)=rstack(ptstk-nbpara+i)
        enddo
        call lgncur2(rstack(ptstk-nbpara+1),2,fmark,vecteur,.true.)
      elseif(contexte.eq.tenseur)then
        if(tnblgc(fmark).lt.maxlgc)then
          tnblgc(fmark)=tnblgc(fmark)+1
        else
          call instxt(outfil,'INTEGRAL CURVE TENSOR:Plus de place'      #FR
c         call instxt(outfil,'INTEGRAL CURVE TENSOR:No more room'       #GB
     +       //' pour memoriser les lignes de force')                   #FR
c    +       //' to memorized strength lines')                          #GB
          call afftxt(outfil)
          call dring
        endif
        do i=1,dimfen(fmark)
          tlgcur(i,tnblgc(fmark),fmark)=rstack(ptstk-nbpara+i)
        enddo
        call lgncur2(rstack(ptstk-nbpara+1),2,fmark,tenseur,.true.)
      elseif(contexte.eq.decoration)then
      elseif(contexte.eq.comment_voir)then
      endif
       ptstk=ptstk-nbpara
       goto 10000

5084   continue
c     tensor
       contexte=tenseur
       itrsdb(3,fmark)=tenseur
       ptstk=ptstk-nbpara
       goto 10000

5085   continue
c      no_cut
       cutbd(fmark)=coupe+1
       ptstk=ptstk-nbpara
       goto 10000

5086   continue
c     shrink
       shrink(fmark)=min(max(0.,rstack(ptstk)),0.9)
       ptstk=ptstk-nbpara
       goto 10000

5087   continue
c     faces_vues
       qvoir(fmark)=faces_vues
       ptstk=ptstk-nbpara
       goto 10000

5088   continue
c     faces_cachees
       qvoir(fmark)=faces_cachees
       ptstk=ptstk-nbpara
       goto 10000

5089   continue
c     line_skin
       qvoir(fmark)=peau_traits
       ptstk=ptstk-nbpara
       goto 10000

5090   continue
c     no_skin
       qvoir(fmark)=pas_peau
       ptstk=ptstk-nbpara
       goto 10000

5091   continue
c     coplanarity
       coplan(fmark)=rstack(ptstk) ! angle en degres         ptstk=ptstk-nbpara
       goto 10000

5092   continue
c     references
       typtra(fmark)=references
       ptstk=ptstk-nbpara
       goto 10000

5093   continue
c     numbers
       typtra(fmark)=numeros
       k=1
       numtra(k,fmark)=-abs(stack(ptstk))  ! en negatif pour le numero particulier
       ptstk=ptstk-nbpara
       goto 10000

5094   continue
c     nodes
       if(typtra(fmark).eq.aucun)then
         k=0
       elseif(typtra(fmark).eq.numeros)then
         k=1
       elseif(typtra(fmark).eq.references)then
         k=2
       endif
       numtra(k,fmark)=noeuds
       ptstk=ptstk-nbpara
       goto 10000

5095   continue
c     edges
       if(typtra(fmark).eq.aucun)then
         k=0
       elseif(typtra(fmark).eq.numeros)then
         k=1
       elseif(typtra(fmark).eq.references)then
         k=2
       endif
       numtra(k,fmark)=aretes
       ptstk=ptstk-nbpara
       goto 10000

5096   continue
c     faces
       if(typtra(fmark).eq.aucun)then
         k=0
       elseif(typtra(fmark).eq.numeros)then
         k=1
       elseif(typtra(fmark).eq.references)then
         k=2
       endif
       numtra(k,fmark)=faces
       ptstk=ptstk-nbpara
       goto 10000

5097   continue
c     domains
       if(typtra(fmark).eq.aucun)then
         k=0
       elseif(typtra(fmark).eq.numeros)then
         k=1
       elseif(typtra(fmark).eq.references)then
         k=2
       endif
       numtra(k,fmark)=sous_dom
       ptstk=ptstk-nbpara
       goto 10000

5098   continue
c     nothing
      if(debug)print*,' nothing'
      if(contexte.eq.decoration)then ! decoration vide
        chxcom=vide
        if(debug)print*,'decoration  nothing'
        goto 50020
      else
       typtra(fmark)=aucun
       if(debug)print*,' comment_voir nothing'
      endif
       ptstk=ptstk-nbpara
       goto 10000

5099   continue
c      all
       if(typtra(fmark).eq.aucun)then
         k=0
       elseif(typtra(fmark).eq.numeros)then
         k=1
       elseif(typtra(fmark).eq.references)then
         k=2
       endif
       numtra(k,fmark)=tout
       ptstk=ptstk-nbpara
       goto 10000

5100   continue
c      color_text
       rr=rstack(ptstk-nbpara+1)
       vv=rstack(ptstk-nbpara+2)
       bb=rstack(ptstk-nbpara+3)
       coltxt=zfndtc(rr,vv,bb,r,v,b,nbcolo)
       call setcbt(ptecran,colfnd,coltxt)
       ptstk=ptstk-nbpara
       goto 10000

5101   continue
c      plan
       do i=1,nbpara
         planco(i,fmark)=rstack(ptstk-nbpara+i)
       enddo
       call normpl(fmark) ! normalise l'equation du plan 
       call aff_equa(outfil)
       ptstk=ptstk-nbpara
       goto 10000

5102   continue
c      coords
c       call plan3p(res) 
       ptstk=ptstk-nbpara
       goto 10000

5103   continue
c      transparent
       modcut(fmark) =transpar_cut
       ptstk=ptstk-nbpara
       goto 10000

5104   continue
c      section
       modcut(fmark)=section_cut
       ptstk=ptstk-nbpara
       goto 10000

5105   continue
c      opaque
       modcut(fmark)=opaque_cut
       ptstk=ptstk-nbpara
       goto 10000

5106   continue
c      generation
       if(motcle(stack(ptstk-nbpara+1),l).eq.'section')then
         if(debug)print*,'     generation section'
         call gen_sections(0) 
       elseif(motcle(stack(ptstk-nbpara+1),l).eq.'cut')then
         if(debug)print*,'     generation coupe'
         call gen_sections(1) 
       endif
       ptstk=ptstk-nbpara
       goto 10000

5107   continue
c      cut
       ptstk=ptstk-nbpara
       goto 10000

5108   continue
c     text    decoration
      if(debug)print*,' text decoration'
       chxcom=ctext
c      sauvetage du texte
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,txt_decor,ltxt_decor)
       do k=ltxt_decor,2,-1
         if(txt_decor(k:k) .ne. ' ') goto 51080
       enddo
51080  continue
       ltxt_decor=k
       if(debug)print*,'decoration  text "',txt_decor(1:ltxt_decor),'"'
       goto 50020

5109   continue
c     at
      if(debug)print*,'at',contexte,' size_liste=',size_liste
      if(contexte.eq.isovaleurs)then
        do i=1,size_liste
          if(i+1.lt.nbvals(fmark))then
            valbas(i+1,fmark)=xm(tete_liste+i)
          endif
        enddo
        if(tete_liste.gt.0) call aldydl(m,tete_liste)
        tete_liste=0
        size_liste=0
        call ctrl_iso
        call qcoiso(fmark)
        if(debug)print*,'isovaleur at'
      elseif(contexte.eq.decoration)then
        do i=1,min(nbpara,3)
          p1com(i)=rstack(ptstk-nbpara+i)
          p2com(i)=p1com(i)
        enddo
        if(ctypc)then ! util
          tyccom(0)=1
          if(debug)print*,'decorations at util ',p1com
        else          ! % fenetre
          tyccom(0)=0
          if(debug)print*,'decorations at ',p1com
        endif
        ctypc=.false.
      endif
       ptstk=ptstk-nbpara
       goto 10000

5110   continue
c     size
       sizcom=rstack(ptstk)
       if(debug)print*,'size  ',sizcom
       ptstk=ptstk-nbpara
       goto 10000

5111   continue
c     angle
       angcom=rstack(ptstk)
       if(debug)print*,'angle  ',angcom
       ptstk=ptstk-nbpara
       goto 10000

5112   continue
c      centring
       ctxcom=rstack(ptstk-1)
       ctycom=rstack(ptstk)
       if(debug)print*,'centring  ',ctxcom,ctycom
       ptstk=ptstk-nbpara
       goto 10000

5113   continue
c     thick
       thicom=rstack(ptstk)
       if(debug)print*,'thick  ',thicom
       ptstk=ptstk-nbpara
       goto 10000

5114   continue
c     named
      if(debug)print*,'named.   PTSTK=',ptstk
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk
     +                ,indir,deb1,fin1,namf,lnamf)
       if(debug)print*,' named "',namf(1:lnamf),'"'
       ptstk=ptstk-nbpara
       goto 10000

5115   continue
c     equations
      if(debug)print*,'equations.   PTSTK=',ptstk
      do i=1,nbpara
       call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk-nbpara+i
     +                ,indir,deb1,fin1,equa(i),lequa(i))
       if(debug)print*,' equations(',i,')= "',equa(i)(1:lequa(i)),'"'
      enddo
       ptstk=ptstk-nbpara
       goto 10000

5116   continue
       if(debug)print*,'     number',stack(ptstk),' fmark=',fmark
       iival=stack(ptstk)
       if(contexte.eq.isovaleurs)then
         nbiso(fmark)=min(max(iival,nbvals(fmark)-1),maxiso)
         if(nbvals(fmark).eq.1)nbiso(fmark)=0     ! cas d'une seule valeur 
         if(debug)print*,'      number de isovaleur',nbiso(fmark)
         call ctrl_iso
         call qcoiso(fmark)
       endif
       ptstk=ptstk-nbpara
       goto 10000

5117   continue
      if(debug)print*,'     no_interpretation'
      if(fmark.le.0)then
        ptstk=ptstk-nbpara
        goto 10000
      endif
      itrsdb(1,fmark)=no_interprete
      itrsdb(2,fmark)=no_interprete
      itrsdb(3,fmark)=no_interprete
      vnblgc(fmark)=0 ! nombre de lignes de courant memeoisees
      tnblgc(fmark)=0 ! nombre de lignes de courant memorisees
       contexte=no_interprete
       ptstk=ptstk-nbpara
       goto 10000

5118   continue
c     LIBRE
      ptstk=ptstk-nbpara
      goto 10000
   
5119  continue
c     new  dynamique
      adr1=stack(ptstk)
      if(debug)then
         print*,'     new dynamique'
         print*,' adresse du pointeur:',adr1
         do i=1,nbpara-1
           print*,' max indice',i,' =',stack(ptstk-nbpara+i)
         enddo
      endif
      k=1
      do i=1,nbpara-1
        k=k*stack(ptstk-nbpara+i)
      enddo
      if(debug)then
        print*,'taille totale du tableau:',k,' old pointer:',mem(adr1)
      endif
      call aldyalc(mem(debdyn),k+nbpara,mem(adr1),'ygrun new dynamique')
      if(mem(adr1).le.0)then
        print*,'NEW DYNAMIQUE A DETECTE UNE ERREUR D''ALLOCATION:'
        call dring
        print*,'etat memoire dynamique'
        call aldyimc(mem(debdyn))    
        print*,'etat super tableau'
        call aldyimc(mem)   
        ptstk=ptstk-nbpara
        goto 10000
      endif
      mem(adr1)=mem(adr1)+debdyn-1   ! translation d'adresse
      if(debug)then
        print*,'  adresse dans mem=mem(adr1):',mem(adr1)
      endif
      mem(mem(adr1))=nbpara-1   ! nombre d'indices
      do i=1,nbpara-1    ! les max des indices
        mem(mem(adr1)+i)=stack(ptstk-nbpara+i)
      enddo
      ptstk=ptstk-nbpara
      goto 10000

5120  continue
c     free  d'un dynamique
      adr1=stack(ptstk)
      if(debug)then
         print*,'     free dynamique'
         print*,' adresse du pointeur:',adr1,' mem(adr1)=',mem(adr1)
      endif
      j=mem(adr1)-debdyn+1
      call aldydl(mem(debdyn),j)
      mem(adr1)=-1
      ptstk=ptstk-nbpara
      goto 10000

5121  continue
      if(debug)print*,'     get'
      iparam=1
      call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,chaine1,l1,nbxbuf,1,iparam,pto,typag)
      iparam=iparam+1
      adr1=stack(ptstk-nbpara+iparam)  ! tableau dynamique
      if(typstk(ptstk-nbpara+iparam).eq.dynamique)then
        if(debug)then
          print*,'adr1=:',adr1
          print*,'mem(adr1)=:',mem(adr1)
          print*,'nombre indice dyn:',mem(mem(adr1))
        endif
        adr1=mem(adr1) + mem(mem(adr1)) + 1  ! ajoute decalage=nombre d'indices
      endif
      if(debug)print*,'get adr1=',adr1
      l=0
      call getset('get',dimc,stypcle,typcle,chaine1,l1
     +         ,rmem(adr1),l,pto,typag)
      ptstk=ptstk-nbpara
      goto 10000

5122  continue
      if(debug)then
        print*,'     set'
        do i=1,nbpara
          print*,'    stack(',i,') =',stack(ptstk-nbpara+i)
     +              ,' typstk(',i,')=',typstk(ptstk-nbpara+i)
        enddo
      endif
      iparam=1
      call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,chaine1,l1,nbxbuf,1,iparam,pto,typag)
      iparam=iparam+1
      adr1=stack(ptstk-nbpara+iparam) 
      if(typstk(ptstk-nbpara+iparam).eq.dynamique)then
        if(debug)then
          print*,'adr1=:',adr1
          print*,'mem(adr1)=:',mem(adr1)
          print*,'nombre indice dyn:',mem(mem(adr1))
        endif
        adr1=mem(adr1) + mem(mem(adr1)) + 1  ! ajoute decalage=nombre d'indices
      endif
      if(debug)
     +    print*,'set adr1=',adr1,' iparam=',iparam,' nbpara=',nbpara
      l=0
      if(iparam.lt.nbpara)then  ! le dernier parametre
        iparam=iparam+1    
        l=stack(ptstk-nbpara+iparam)   ! nombre d'elements si on creer le nom
      endif
      if(debug)print*,'set  nb=',l
      call getset('set',dimc,stypcle,typcle,chaine1,l1
     +         ,rmem(adr1),l,pto,typag)
      ptstk=ptstk-nbpara
      goto 10000

5123  continue
       if(debug)print*,'     sizeof'
      iparam=1
      call nomgraph(mem,sizmem,stack,debstr,finstr,ptstk,typstk
     +   ,indir,deb1,fin1,nbpara,dimc,stypcle,typcle
     +   ,chaine1,l1,nbxbuf,1,iparam,pto,typag)
      if(pto.le.0)then
        print*,'ERROR:Abandon de SIZEOF'
        ptstk=ptstk-nbpara
        goto 10000
      endif
      call sizeof(dimc,stypcle,typcle,chaine1,l1,bornes,box,pto)
      iparam=iparam+1
       j=0
       do i=iparam,nbpara
         j=j+1
         adr1=stack(ptstk-nbpara+i) 
         if(debug)then
           print*,'borne',j,' =',bornes(j),' numero parametre:',i
     +           ,'  en ',adr1
         endif
         mem(adr1)=bornes(j)
       enddo
cc     boite d'encombrement  
c      do i=1,6
c        print*,'box(',i,')=',box(i)
c        mem(stack(ptstk)+i-1)=box(i)
c      enddo
      ptstk=ptstk-nbpara
      goto 10000

5124  continue
      if(debug)print*,'     nb_colors'
      adr1=stack(ptstk-nbpara+1) 
      call inbcol(mem(adr1))
      nbcolo=mem(adr1)
      ptstk=ptstk-nbpara
      goto 10000

5125  continue
      if(debug)print*,'     critic'
      if(contexte.eq.vecteur)then
        if(stack(ptstk).eq.vrais)then
          crivct(fmark)=.true.
        else
          crivct(fmark)=.false.
        endif
      elseif(contexte.eq.tenseur)then
        if(stack(ptstk).eq.vrais)then
          critsr(fmark)=.true.
        else
          critsr(fmark)=.false.
        endif
      endif 
      ptstk=ptstk-nbpara
      goto 10000

5126  continue
      if(debug)print*,'     idem',stack(ptstk-nbpara+1)
     +               ,' contexte=',contexte
      if(contexte.eq.isovaleurs)then
        ptf=stack(ptstk-nbpara+1)
        call getfen(ptf,lev)
        if(lev.le.0)then
          print*,'IDEM_ISO:ERREUR: La fenetre numero',ptf
     +                   ,' n''existe pas'
          ptstk=ptstk-nbpara
          goto 10000
        elseif(nlev.eq.0)then
          print*,'IDEM_ISO: Vous n''avez pas montre une fenetre!'
          ptstk=ptstk-nbpara
          goto 10000
        endif
        call copy_iso(ptf,fmark)  ! recupere les caracteristiques d'isovaleurs
                                  ! de la fenetre ptf
        call ctrl_iso
        call qcoiso(fmark)
      elseif(contexte.eq.visu3d)then
        ptf=stack(ptstk-nbpara+1)
        call getfen(ptf,lev)
        if(lev.le.0)then
          print*,'IDEM_VISU3D:ERREUR: La fenetre numero',ptf
     +              ,' n''existe pas'
          ptstk=ptstk-nbpara
          goto 10000
        elseif(nlev.eq.0)then
          print*,'IDEM_VISU3D: Vous n''avez pas montre une fenetre!'
          ptstk=ptstk-nbpara
          goto 10000
        endif
        do i=1,3
          pobs(i,fmark)=pobs(i,ptf)
          pvu(i,fmark) =pvu(i,ptf)
        enddo
        alpha(fmark)=alpha(ptf)
        verti(fmark)=verti(ptf)
      else
        print*,'ERREUR:IDEM contexte inconnu',contexte
      endif
      ptstk=ptstk-nbpara
      goto 10000
          
5127  continue
      if(debug)print*,'     nb_bases'
      call getchn(mem,sizmem,stack,mxstk,debstr,finstr,ptstk-nbpara+1
     +                ,indir,deb1,fin1,buf,lbuf)
      if(buf(1:lbuf).eq.'standard')then
        i=5
      elseif(buf(1:lbuf).eq.'thermic')then
        i=6
      elseif(buf(1:lbuf).eq.'full')then
        i=7
      elseif(buf(1:lbuf).eq.'bw')then
        i=6
      elseif(buf(1:lbuf).eq.'rain_bow')then
        i=6
      else
        print*,'NB_BASES:Nom de table d''isovaleurs inconnu:"'
     +            ,buf(1:lbuf),'"'
        i=5
      endif
      adr1=stack(ptstk-nbpara+2) 
      mem(adr1)=i
      ptstk=ptstk-nbpara
      goto 10000

5128  continue
      if(debug)print*,'     ratio',contexte,' size_liste=',size_liste
      if(contexte.eq.isovaleurs)then
        do i=1,size_liste
          if(i.lt.nbvals(fmark))then
            raibas(i,fmark)=xm(tete_liste+i)
          endif
        enddo
        if(debug)print*,'Raibas=',(raibas(i,fmark),i=1,nbvals(fmark))
        if(tete_liste.gt.0) call aldydl(m,tete_liste)
        tete_liste=0
        size_liste=0
        call ctrl_iso
        call qcoiso(fmark)
      elseif(contexte.eq.decoration)then
      endif
      ptstk=ptstk-nbpara
      goto 10000

5129  continue
      if(debug)print*,'     density',contexte,' size_liste=',size_liste
      if(contexte.eq.isovaleurs)then
        do i=1,size_liste
          if(i.lt.nbvals(fmark))then
            denbas(i,fmark)=xm(tete_liste+i)
          endif
        enddo
        if(debug)print*,'Denbas=',(denbas(i,fmark),i=1,nbvals(fmark))
        if(tete_liste.gt.0) call aldydl(m,tete_liste)
        tete_liste=0
        size_liste=0
        call ctrl_iso
        call qcoiso(fmark)
      elseif(contexte.eq.decoration)then
      endif
      ptstk=ptstk-nbpara
      goto 10000

5130   continue
c     v_shrink
       vshrnk(fmark)=min(max(0.,rstack(ptstk)),0.9)
       ptstk=ptstk-nbpara
       goto 10000

5131   continue
c      color_face
       rr=rstack(ptstk-nbpara+1)
       vv=rstack(ptstk-nbpara+2)
       bb=rstack(ptstk-nbpara+3)
       colfac(fmark)=zfndtc(rr,vv,bb,r,v,b,nbcolo)
       ptstk=ptstk-nbpara
       goto 10000
          
5132   continue
       if(debug)print*,'geo'
       spciso=geo_iso
       call initbas(fmark,0)
       call qcoiso(fmark) 
       ptstk=ptstk-nbpara
       goto 10000
         
5133   continue
c     integral_coef
      if(contexte.eq.isovaleurs)then
      elseif(contexte.eq.deformee)then
      elseif(contexte.eq.vecteur)then
        coflgv(fmark)=rstack(ptstk)
      elseif(contexte.eq.tenseur)then
        coflgt(fmark)=rstack(ptstk)
      elseif(contexte.eq.decoration)then
      elseif(contexte.eq.comment_voir)then
      endif
       ptstk=ptstk-nbpara
       goto 10000
         
5134   continue
c     integral_scale
      if(contexte.eq.isovaleurs)then
      elseif(contexte.eq.deformee)then
      elseif(contexte.eq.vecteur)then
        echlgv(fmark)=nint(rstack(ptstk))
      elseif(contexte.eq.tenseur)then
        echlgt(fmark)=nint(rstack(ptstk))
      elseif(contexte.eq.decoration)then
      elseif(contexte.eq.comment_voir)then
      endif
       ptstk=ptstk-nbpara
       goto 10000

5135   continue
c      util
       ctypc=.true.  ! unitees utilisateur
       if(debug)print*,'util    coordonnees utilisateur'
       ptstk=ptstk-nbpara
       goto 10000

 5136  continue
c      color_fond ecran
       rr=rstack(ptstk-nbpara+1)
       vv=rstack(ptstk-nbpara+2)
       bb=rstack(ptstk-nbpara+3)
       colfnd=zfndtc(rr,vv,bb,r,v,b,nbcolo)
       call setcbt(ptecran,colfnd,coltxt)
       ptstk=ptstk-nbpara
       goto 10000

10000  continue
       end
