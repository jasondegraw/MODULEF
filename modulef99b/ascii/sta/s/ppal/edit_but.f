      include 'edit_but_code.ins'
c      print*,'ACTION NUMERO:',act,ptbut
      action=0
      if(act.ne.0.and.act.ne.-1)then
        call inqbut(ptbut,typbt,cod,lcod,icod,itm,litm,valgr
     +             ,onof,desbt,afic,rflx)
      endif
       
      if(act.eq.0)return
      if(act.eq.-1)then
        ptf =ptccod('ecran')
        ptnx=ptccod('grillex')
        ptny=ptccod('grilley')
        ptout=ptccod('outpad')
        call butaff(ptf) !efface l'ecran
        call colbut(ptf,colfnd,coltxt)
        call ligh3(-1,-1,coltxt)
        call grille(xycm(1,ptf),int(valgra(ptnx)),int(valgra(ptny)))
        pstack=0
        call iqmxbt(nbbut,mxbut)   ! retourne nombre de boutons , nombre maxi de boutons
        nbbutc=0 ! pas de boutons cree
        linput=0
        count=0
        resfil='scratch'
        lres=7
        savfil='scratch'
        lsav=7
        do i=1,maxite   ! pas de liens pour les boutons des menus
          linkbt(i)=-1
        enddo
        colmn=1
        adrbut=0   ! fin de liste
        do i=1,4
          f(i)=xynorm(i,ptf) ! fenetre utilisateur en relatif
          fcm(i)=xycm(i,ptf) ! fenetre utilisateur en cm.
        enddo
c       trace la fenetre utilisateur
        call thick(epais)
        call draw3(0)
        call rect(fcm(1),fcm(3),fcm(2),fcm(4))
      return
      endif
      goto(    1,    2,    3,    4,    5,    6,    7,    8,    9,   10
     +    ,   11,   12,   13,   14,   15,   16,   17,   18,   19,   20
     +    ,   21,   22,   23,   24,   25,   26,   27,   28,   29,   30
     +    ,   31,   32,   33,   34,   35,   36,   37,   38,   39,   40
     +    ,   41,   42,   43
     +            ),act -    0
        print*,'action inconnue!...',act
        call tilt
      
    1 continue
c     [push]
c       push coordonnees relatives dans l'ecran
        pstack=pstack+1
        if(pstack.gt.2)pstack=1
        xstack(pstack)=round(xx,int(valgra(ptnx)))
        ystack(pstack)=round(yy,int(valgra(ptny)))
      return
    2 continue
c     [creer]
        if( min(xstack(1),xstack(2)).lt.f(1)-0.05
     +  .or.max(xstack(1),xstack(2)).gt.f(2)+0.05
     +  .or.min(ystack(1),ystack(2)).lt.f(3)-0.05
     +  .or.max(ystack(1),ystack(2)).gt.f(4)+0.05 )then
          call instxt(ptout,'ERREUR HORS DE LA FENETRE UTILISATEUR')    #FR
c         call instxt(ptout,'ERROR OUT OF THE USER WINDOW')             #GB
          call afftxt(ptout)
          print*,bell,bell
          return
        endif
        do pt=mxbut,mxbut-nbbutc+1,-1   ! pour recuperer un bouton detruit
          if(typbut(pt).eq.0)then
            goto 333
          endif
        enddo
        nbbutc=nbbutc+1
        pt=mxbut-nbbutc+1
        if(pt.le.nbbut)then
          call instxt(ptout,'PLUS DE PLACE LIBRE POUR LES BOUTONS!!!!') #FR
c         call instxt(ptout,'NO MORE ROOM FOR BUTONS!!!!')              #GB
          call afftxt(ptout)
          print*,'mxbut=',mxbut,' nbbutc=',nbbutc
          return
        endif
333     continue
        count=count+1
        appear(pt)=0     ! apparence normale
        nbline(pt)=1
        memtxt(pt)=1
        pttxt(pt)=-1     ! adresse de la memoire de texte
        bastxt(pt)=-1    ! bas du texte
        pretxt(pt)=-1    ! 1ere ligne vue
        angles(1,pt)=0.
        angles(2,pt)=pi/2.
        minmax(1,pt)=0.
        minmax(2,pt)=1.
        valgra(pt)=0.5
        nbgrad(pt)=5
        if(code(ptcree).eq.'new_but')then
          typbut(pt)=but
          item(pt)='bouton'
          litem(pt)=6
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_cadr')then
          typbut(pt)=cadr
          if(lsav.ne.0)then
            item(pt)='cadre'//savfil(1:lsav)
            litem(pt)=5+lsav
          else
            item(pt)='cadre'
            litem(pt)=5
          endif
          desbut(pt)=.false.
        elseif(code(ptcree).eq.'new_commen')then
          typbut(pt)=comment
          if(lsav.ne.0)then
            item(pt)='comment'//savfil(1:lsav)
            litem(pt)=7+lsav
          else
            item(pt)='comment'
            litem(pt)=7
          endif
          desbut(pt)=.false.
        elseif(code(ptcree).eq.'new_ecran')then
          typbut(pt)=tecran
          item(pt)='ecran'
          litem(pt)=5
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_intxt')then
          typbut(pt)=intxt
          item(pt)='intext'
          litem(pt)=6
          nbline(pt)=16
          memtxt(pt)=64
          nligtx=nligtx+1
          pttxt(pt)=nligtx     ! adresse de la memoire de texte
          bastxt(pt)=nligtx    ! bas du texte
          pretxt(pt)=nligtx    ! 1ere ligne vue
          nligtx=nligtx+memtxt(pt)-1 ! pres pour le coup suivant
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_outxt')then
          typbut(pt)=outxt
          item(pt)='outext'
          litem(pt)=6
          nbline(pt)=16
          memtxt(pt)=64
          nligtx=nligtx+1
          pttxt(pt)=nligtx     ! adresse de la memoire de texte
          bastxt(pt)=nligtx    ! bas du texte
          pretxt(pt)=nligtx    ! 1ere ligne vue
          nligtx=nligtx+memtxt(pt)-1 ! pres pour le coup suivant
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_curs')then
          typbut(pt)=curs
          item(pt)='Curseur'
          litem(pt)=7
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_curs1')then
          typbut(pt)=curs
          appear(pt)=1     ! apparence curseur plein
          item(pt)='Curseur'
          litem(pt)=7
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_curs2')then
          typbut(pt)=curs
          appear(pt)=2     ! apparence curseur vertical
          item(pt)='C\\u\\r\\s\\e\\u\\r'
          litem(pt)=13
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_curs3')then
          typbut(pt)=curs
          appear(pt)=3     ! apparence curseur galvanometre horizontal
          item(pt)='Curseur'
          litem(pt)=7
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_curs4')then
          typbut(pt)=curs
          appear(pt)=4     ! apparence curseur galvanometre vertical
          item(pt)='C\\u\\r\\s\\e\\u\\r'
          litem(pt)=13
          desbut(pt)=.true.
        elseif(code(ptcree).eq.'new_curs5')then
          typbut(pt)=curs
          appear(pt)=5     ! apparence curseur digital horizontal
          item(pt)='Curseur'
          litem(pt)=13
          desbut(pt)=.true.
        else
          call instxt(ptout,'Mauvais type_creer !!')                    #FR
c         call instxt(ptout,'Wrong type_creer !!')                      #GB
          call afftxt(ptout)
          print*,'ptcree=',ptcree
          print*,'code(ptcree)="',code(ptcree)(1:lcode(ptcree)),'"'
          return
        endif
        call encod(dble(count),0.1d0,item(pt)(litem(pt)+1:),i)
        litem(pt)=litem(pt)+i
        code(pt)=item(pt)
        lcode(pt)=litem(pt)
        icode(pt)=count
        xynorm(1,pt)=min(xstack(1),xstack(2))
        xynorm(2,pt)=max(xstack(1),xstack(2))
        xynorm(3,pt)=min(ystack(1),ystack(2))
        xynorm(4,pt)=max(ystack(1),ystack(2))
        butcol(pt)=1
        reflx(pt)=0
        onoff(pt)=.false.
        affic(pt)=.true.
        afibut(pt)=.true.
        siztxt(pt)=0.44
        pstack=0
      return
    3 continue
c     [affich]
        if(pt.le.0)return
        call prpbut(xycm(1,ptf),pt)
        call butaff(pt)
        call colbut(pt,colfnd,coltxt)
        call ligh3(-1,-1,coltxt)
        if(typbut(pt).eq.outxt.and.affic(pt))then
          do i=1,nbline(pt)
            write(buf,'(a,i3)')'Ligne numero:',i
            call instxt(pt,buf)
          enddo
          call afftxt(pt)
        elseif(typbut(pt).eq.tecran.and.affic(pt))then
          call masqu2(-10.,10.,-10.,10.)
          call fentr2(xycm(1,pt),xycm(2,pt),xycm(3,pt),xycm(4,pt))
          if(desbut(pt))then
            call draw3(0)
          else
            call draw3(2)
          endif
          call thick(epais)
          call mov2to(-8.,-8.)
          call lin2to(0.,8.)
          call lin2to(8.,-8.)
          call lin2to(-8.,-8.)
          call mov2to(3.,0.)
          do i=1,16
            call lin2to(3.*cos(i*6.28/16.),3.*sin(i*6.28/16.))
          enddo
        endif
      return
    4 continue
c     [type_creer]
        ptcree=ptbut
        pt=-1
      return
    5 continue
c     <detect>
        do pt=mxbut,mxbut-nbbutc+1,-1
          if(affic(pt))then
          if(xxcm.ge.xycm(1,pt).and.xxcm.le.xycm(2,pt).and.
     +       yycm.ge.xycm(3,pt).and.yycm.le.xycm(4,pt))then
            if(typbut(pt).eq.cadr)then
              if(  xxcm-xycm(1,pt).lt.chanfr
     +         .or.xycm(2,pt)-xxcm.lt.chanfr
     +         .or.yycm-xycm(3,pt).lt.chanfr
     +         .or.xycm(4,pt)-yycm.lt.chanfr )then
                onoff(pt)=.not.onoff(pt)    ! on fait in clignotement
                call butaff(pt)
                onoff(pt)=.not.onoff(pt)
                call butaff(pt)
                action=0
                return
              endif
            elseif(typbut(pt).gt.0)then
              onoff(pt)=.not.onoff(pt)      ! on fait in clignotement
              call butaff(pt)
              onoff(pt)=.not.onoff(pt)
              call butaff(pt)
              action=0
              return
            endif
          endif
          endif
        enddo
        pt=-1
        action=1
        call instxt(ptout
     +      ,'On n''a rien detecter?? Visez les boutons!!')             #FR
c    +      ,'We do not detect any thing?? Pick some button!!')         #GB
        call afftxt(ptout)
      return
    6 continue
c     [detruire]
        call clearf(pt)
        typbut(pt)=0
        pt=-1
      return
    7 continue
c     [modifier]
        if( min(xstack(1),xstack(2)).lt.f(1)-0.05
     +  .or.max(xstack(1),xstack(2)).gt.f(2)+0.05
     +  .or.min(ystack(1),ystack(2)).lt.f(3)-0.05
     +  .or.max(ystack(1),ystack(2)).gt.f(4)+0.05 )then
          call instxt(ptout,'ERREUR HORS DE LA FENETRE UTILISATEUR')    #FR
c         call instxt(ptout,'ERROR OUT OF THE USER''S WINDOW'           #GB
          call afftxt(ptout)
          print*,bell,bell
          return
        endif
        call clearf(pt)
        xynorm(1,pt)=min(xstack(1),xstack(2))
        xynorm(2,pt)=max(xstack(1),xstack(2))
        xynorm(3,pt)=min(ystack(1),ystack(2))
        xynorm(4,pt)=max(ystack(1),ystack(2))
        pstack=0
      return
    8 continue
c     [bouger]
        dx=xynorm(2,pt)-xynorm(1,pt)
        dy=xynorm(4,pt)-xynorm(3,pt)
        milx=(xynorm(1,pt)+xynorm(2,pt))*0.5
        mily=(xynorm(3,pt)+xynorm(4,pt))*0.5
        xx=xstack(1)
        yy=ystack(1)
        if(xx.lt.milx)then  ! pointe a gauche
          if(yy.lt.mily)then   !pointe en bas
            ff(1)=xstack(2)
            ff(3)=ystack(2)
            ff(2)=ff(1)+dx
            ff(4)=ff(3)+dy
          else                ! pointe en haut
            ff(1)=xstack(2)
            ff(3)=ystack(2)-dy
            ff(2)=ff(1)+dx
            ff(4)=ff(3)+dy
          endif
        else               ! pointe a droite
          if(yy.lt.mily)then   !pointe en bas
            ff(1)=xstack(2)-dx
            ff(3)=ystack(2)
            ff(2)=ff(1)+dx
            ff(4)=ff(3)+dy
          else                ! pointe en haut
            ff(1)=xstack(2)-dx
            ff(3)=ystack(2)-dy
            ff(2)=ff(1)+dx
            ff(4)=ff(3)+dy
          endif
        endif
        if( ff(1).lt.f(1)-0.05
     +  .or.ff(2).gt.f(2)+0.05
     +  .or.ff(3).lt.f(3)-0.05
     +  .or.ff(4).gt.f(4)+0.05 )then
          call instxt(ptout,'ERREUR HORS DE LA FENETRE UTILISATEUR')    #FR
c         call instxt(ptout,'ERROR OUT OF THE USER''S WINDOW'           #GB
          call afftxt(ptout)
          print*,bell,bell
          return
        endif
        call clearf(pt)
        do i=1,4
           xynorm(i,pt)=ff(i)
        enddo
        pstack=0
      return
    9 continue
c     [on]
        onoff(pt)=.true.
        call quid1(pt)
      return
   10 continue
c     [off]
        onoff(pt)=.false.
        call quid1(pt)
      return
   11 continue
c     [designable]
        desbut(pt)=.true.
        call quid1(pt)
      return
   12 continue
c     [not_designable]
        desbut(pt)=.false.
        call quid1(pt)
      return
   13 continue
c     [affichable]
        afibut(pt)=.true.
        call quid1(pt)
      return
   14 continue
c     [not_affichable]
        afibut(pt)=.false.
        call quid1(pt)
      return
   15 continue
c     [in_texte]
        input=txt
        linput=ltxt
      return
   16 continue
c     [nu_reflexe]
        reflx(pt)=0
        if(linput.gt.0)then
          status=3 ! init
          reflx(pt)=max(0.,lgqnu(input(1:linput),status,ptout))
          if(status.ne.0)reflx(pt)=0
        endif
        call quid1(pt)
      return
   17 continue
c     [nu_coul]
        butcol(pt)=nucoul
        call quid1(pt)
      return
   18 continue
c     [code]
        code(pt)=input
        lcode(pt)=linput
        call quid1(pt)
      return
   19 continue
c     [icode]
        icode(pt)=0
        if(linput.gt.0)then
          status=3 ! init
          icode(pt)=lgqnu(input(1:linput),status,ptout)
          if(status.ne.0)icode(pt)=0
        endif
        call quid1(pt)
      return
   20 continue
c     [texte]
        item(pt)=input
        litem(pt)=linput
      return
   21 continue
c     [line_mem]
        memtxt(pt)=1
        if(linput.gt.0)then
          status=3 ! init
          memtxt(pt)=max(1.,lgqnu(input(1:linput),status,ptout))
          if(status.ne.0)memtxt(pt)=1
        endif
        call quid1(pt)
      return
   22 continue
c     [taille_txt]
        siztxt(pt)=0.2
        if(linput.gt.0)then
          status=3 ! init
          siztxt(pt)=max(0.2,lgqnu(input(1:linput),status,ptout))
          if(status.ne.0)siztxt(pt)=0.2
        endif
        call quid1(pt)
      return
   23 continue
c     [val_min]
        minmax(1,pt)=0.
        if(linput.gt.0)then
          status=3 ! init
          minmax(1,pt)=lgqnu(input(1:linput),status,ptout)
          if(status.ne.0)minmax(1,pt)=0.
        endif
        if(minmax(1,pt).eq.minmax(2,pt))then
          minmax(2,pt)=minmax(2,pt)+1.
        endif
        if(valgra(pt).lt.min(minmax(1,pt),minmax(2,pt))
     +   .or.valgra(pt).gt.max(minmax(1,pt),minmax(2,pt)) )then
          valgra(pt)=(minmax(1,pt)+minmax(2,pt))/2.
        endif
        call quid1(pt)
      return
   24 continue
c     [val_max]
        minmax(2,pt)=1.
        if(linput.gt.0)then
          status=3 ! init
          minmax(2,pt)=lgqnu(input(1:linput),status,ptout)
          if(status.ne.0)minmax(2,pt)=1.
        endif
        if(minmax(1,pt).eq.minmax(2,pt))then
          minmax(2,pt)=minmax(2,pt)+1.
        endif
        if(valgra(pt).lt.min(minmax(1,pt),minmax(2,pt))
     +   .or.valgra(pt).gt.max(minmax(1,pt),minmax(2,pt)) )then
          valgra(pt)=(minmax(1,pt)+minmax(2,pt))/2.
        endif
        call quid1(pt)
      return
   25 continue
c     [val]
        valgra(pt)=0.5
        if(linput.gt.0)then
          status=3 ! init
          valgra(pt)=lgqnu(input(1:linput),status,ptout)
          if(status.ne.0)valgra(pt)=0.5
        endif
        if(valgra(pt).lt.min(minmax(1,pt),minmax(2,pt))
     +   .or.valgra(pt).gt.max(minmax(1,pt),minmax(2,pt)) )then
          valgra(pt)=(minmax(1,pt)+minmax(2,pt))/2.
        endif
        call quid1(pt)
      return
   26 continue
c     [nb_grad]
        nbgrad(pt)=1
        if(linput.gt.0)then
          status=3 ! init
        nbgrad(pt)=min(128.,max(1.,lgqnu(input(1:linput),status,ptout)))
          if(status.ne.0)nbgrad(pt)=1
        endif
        call quid1(pt)
      return
   27 continue
c     [apparence]
        appear(pt)=0
        if(linput.gt.0)then
          status=3 ! init
          appear(pt)=abs(lgqnu(input(1:linput),status,ptout))
          if(status.ne.0)appear(pt)=0
        endif
        if(typbut(pt).eq.curs)then
          appear(pt)=min(appear(pt),5)   ! <= 5
        elseif(typbut(pt).eq.intxt)then
          appear(pt)=min(appear(pt),1)   ! <= 1
        elseif(typbut(pt).eq.outxt)then
          appear(pt)=min(appear(pt),1)   ! <= 1
        elseif(typbut(pt).eq.but)then
          appear(pt)=min(appear(pt),2)   ! <= 2
        else
          appear(pt)=0
        endif
        call quid1(pt)
      return
   28 continue
c     [angl_min]
        valgr=0.
        if(linput.gt.0)then
          status=3 ! init
          valgr=lgqnu(input(1:linput),status,ptout)
          if(status.ne.0)valgr=0.
        endif
        if(valgr.lt.0.)valgr=360.+valgr
        valgr=mod(valgr,360.)
        angles(1,pt)=pi*valgr/180.
        call quid1(pt)
      return
   29 continue
c     [angl_max]
        valgr=90.
        if(linput.gt.0)then
          status=3 ! init
          valgr=lgqnu(input(1:linput),status,ptout)
          if(status.ne.0)valgr=90.
        endif
        if(valgr.le.0.)valgr=360.+valgr
        if(valgr.gt.360.)valgr=360.
        angles(2,pt)=pi*valgr/180.
        call quid1(pt)
      return
   30 continue
c     [quid]
        call quid1(pt)
      return
   31 continue
c     [eteindre]
        do pt=mxbut,mxbut-nbbutc+1,-1
         if(lcode(pt).gt.0.and.linput.gt.0)then
         if(typbut(pt).ne.0.and.
     +   code(pt)(1:lcode(pt)).eq.input(1:linput))then
           affic(pt)=.false.
           call instxt(ptout,'On a trouve le bouton a eteindre:')       #FR
c          call instxt(ptout,'We ca not find button to switch off:')    #GB
           call clrbut(pt,0)
           call quid1(pt)
           return
         endif
         endif
        enddo
        call instxt(ptout,
     +   'ERREUR: On n"a pas trouve de bouton de code: "'               #FR
c    +   'ERROR: We can not find a button with code: "'                 #GB
     +   // input(1:linput) //'"')
        call afftxt(ptout)
        pt=0   ! pas trouve
      return
   32 continue
c     [allumer]
        do pt=mxbut,mxbut-nbbutc+1,-1
         if(lcode(pt).gt.0.and.linput.gt.0)then
         if(typbut(pt).ne.0.and.
     +   code(pt)(1:lcode(pt)).eq.input(1:linput))then
           affic(pt)=.true.
           call instxt(ptout,'On a trouve le bouton a allumer:')        #FR
c          call instxt(ptout,'We find the button to switch on:')        #GB
           call quid1(pt)
           return
         endif
         endif
        enddo
        call instxt(ptout,
     +   'ERREUR: On n"a pas trouve de bouton de code: "'               #FR
c    +   'ERREUR: we do not find the button with the code: "'           #GB
     +   // input(1:linput) //'"')
        call afftxt(ptout)
        pt=0   ! pas trouve
      return
   33 continue
c     [lister]
c       call instxt(ptout,'  ****** List of the code''s buttons ******')#GB
        call instxt(ptout,'  ****** Liste des codes des boutons ******')#FR
        do pt=mxbut,mxbut-nbbutc+1,-1
         if(typbut(pt).gt.0)then
           buf=' '
           write(buf,'(a)') '   code="'//code(pt)(1:lcode(pt))//'"'
           call instxt(ptout,buf)
         endif
        enddo
        call afftxt(ptout)
      return
   34 continue
c     [clean]
          call coltab(colmn,.true.,colfnd,coltxt)
          call clrbut(ptf,colfnd) !efface l'ecran
          call colbut(ptf,colfnd,coltxt)
          call ligh3(-1,-1,coltxt)
          call grille(xycm(1,ptf),int(valgra(ptnx)),int(valgra(ptny)))
      return
   35 continue
c     [rafraichir]
        call clip(.false.)
c       trace la fenetre utilisateur
        call thick(epais)
        call draw3(0)
        call rect(fcm(1),fcm(3),fcm(2),fcm(4))
        do i=mxbut,mxbut-nbbutc+1,-1
          call butaff(i)
          call colbut(i,colfnd,coltxt)
          if(typbut(i).eq.outxt.and.affic(i))then
            call ligh3(-1,-1,coltxt)
            do j=1,nbline(i)
              write(buf,'(a,i3)')'Ligne numero:',j
              call instxt(i,buf)
            enddo
            call afftxt(i)
          elseif(typbut(i).eq.tecran.and.affic(i))then
            call ligh3(-1,-1,coltxt)
            call masqu2(-10.,10.,-10.,10.)
            call fentr2(xycm(1,i),xycm(2,i),xycm(3,i),xycm(4,i))
            if(desbut(i))then
              call draw3(0)
            else
              call draw3(2)
            endif
            call thick(epais)
            call mov2to(-8.,-8.)
            call lin2to(0.,8.)
            call lin2to(8.,-8.)
            call lin2to(-8.,-8.)
            call mov2to(3.,0.)
            do j=1,16
              call lin2to(3.*cos(j*6.28/16.),3.*sin(j*6.28/16.))
            enddo
          endif
        enddo
      return
   36 continue
c     [restaurer]
        if(linput.le.0)then ! restauration par defaut
          input=resfil
          linput=lres
        else
          resfil=input
          lres=linput
        endif
        savfil=resfil
        lsav=lres
        call instxt(ptout
     +    ,'Restaure le fichier "'                                      #FR
c    +    ,'Restaure the file "'                                        #GB
     +     // input(1:linput) // '.boutons"')
        call afftxt(ptout)
        nfic=13
        call readbt(nfic,input(1:linput))
c       essai de restauration du menu de meme nom
        open(nfic,file=input(1:linput)//'.menus'
     +         ,status='OLD',iostat=status)
        if(status.eq.0)then
           read(nfic,*)buf,i
           do j=1,i
             read(nfic,*)buf
           enddo
           read(nfic,*)((rvb(i,j,colmn),i=1,3),j=3,4)
           do j=1,4   ! mise a jour de tcbut)
             call setcol(rvb(1,j,colmn),rvb(2,j,colmn),rvb(3,j,colmn))
             call inqnco(tcbut(j,colmn))
           enddo
           close(nfic)
        endif
        do pt=mxbut,mxbut-nbbutc+1,-1
          afibut(pt)=affic(pt) ! sauve l'etat d'affichage
          call prpbut(xycm(1,ptf),pt)
        enddo
        linput=0
        do i=1,4
          f(i)=xynorm(i,ptf) ! fenetre utilisateur en relatif
          fcm(i)=xycm(i,ptf) ! fenetre utilisateur en cm.
        enddo
        do i=1,maxite   ! pas de liens pour les boutons des menus
          linkbt(i)=-1
        enddo
        adrbut=0   ! fin de liste
      return
   37 continue
c     [add_all]
        do i=mxbut,mxbut-nbbutc+1,-1
          if(typbut(i).gt.0)then
            if(linkbt(i).ge.0)then !le bouton est deja dans un menu!
              call instxt(ptout,
     +             'WARNING ce bouton est deja dans un menu!')          #FR
c    +             'WARNING this buton is still in a menu!')            #GB
              goto 3666
            endif
            linkbt(i)=adrbut
            adrbut=i
          endif
3666      continue
        enddo
        call afftxt(ptout)
      return
   38 continue
c     [sauver_mn]
        if(linput.le.0)then ! sauvetage par defaut
          input=savfil
          linput=lsav
        else
          savfil=input
          lsav=linput
        endif
        lnommn=linput
        nommn=input
        call instxt(ptout
     +   ,'Sauve les menus sur le fichier "'                            #FR
c    +   ,'Save menus on the file "'                                    #GB
     +                   // input(1:linput) // '.menus"')
        call afftxt(ptout)
        nfic=13
        call ecrmn(nfic,input(1:linput))
      return
   39 continue
c     [sauver]
        if(linput.le.0)then ! sauvetage par defaut
          input=savfil
          linput=lsav
        else
          savfil=input
          lsav=linput
        endif
        call instxt(ptout
     +   ,'Sauve les boutons sur les fichiers "'                        #FR
c    +   ,'Save butons on files "'                                      #GB
     +      // input(1:linput) // '.boutons"')
        call instxt(ptout
     +     ,'   et  "' // input(1:linput) // '_data_boutons.ins"')
        call instxt(ptout
     +     ,'   et  "' // input(1:linput) // '.gra_ins"')
        call instxt(ptout
     +     ,'   et  "' // input(1:linput) // '.ftn_ins"')
        call afftxt(ptout)
        nfic=13
        call writbt(nfic,input(1:linput),f)
        linput=0
      return
   40 continue
c     [raz]
        nligtx=nbligt ! premiere ligne de libre
        nucoul=topcoul+1
        nbcoul=topcoul
        do pt=mxbut,mxbut-nbbutc+1,-1
          typbut(pt)=0
        enddo
        nbbutc=0
        do i=1,maxite   ! pas de liens pour les boutons des menus
          linkbt(i)=-1
        enddo
        adrbut=0   ! fin de liste
        do i=1,4
          f(i)=xynorm(i,ptf) ! fenetre utilisateur en relatif
          fcm(i)=xycm(i,ptf) ! fenetre utilisateur en cm.
        enddo
c       trace la fenetre utilisateur
        call thick(epais)
        call draw3(0)
        call rect(fcm(1),fcm(3),fcm(2),fcm(4))
      return
   41 continue
c     [end]
        call instxt(ptout,'FIN DE EDIT_BUT')                            #FR
c       call instxt(ptout,'END OF EDIT_BUT')                            #GB
        call afftxt(ptout)
        call instxt(ptout
     +   ,'Sauve sur les fichiers scratch.boutons"')                    #FR
c    +   ,'Save on files scratch.boutons"')                             #GB
        call instxt(ptout
     +     ,'   et  scratch_data_boutons.ins"')
        call instxt(ptout
     +     ,'   et  scratch.menus"')
        call afftxt(ptout)
        nfic=13
        call writbt(nfic,'scratch',f)
        call ecrmn(nfic,'scratch')
        call enddev(dev)
        stop '" FIN DE EDIT_BUT"'                                       #FR
c       stop '" END OF EDIT_BUT"'                                       #GB
      return
   42 continue
c     [changer_fenetre]
        ff(1)=min(xstack(1),xstack(2))     ! nouvelle fenetre utilisateur en relatif
        ff(2)=max(xstack(1),xstack(2))
        ff(3)=min(ystack(1),ystack(2))
        ff(4)=max(ystack(1),ystack(2))
        do i=mxbut,mxbut-nbbutc+1,-1
          xynorm(1,i)=(xynorm(1,i)-f(1))/(f(2)-f(1))
          xynorm(1,i)=round(xynorm(1,i)*(ff(2)-ff(1)) + ff(1)
     +                     ,int(valgra(ptnx)))
          xynorm(1,i)=max(xynorm(1,i),ff(1))
          xynorm(2,i)=(xynorm(2,i)-f(1))/(f(2)-f(1))
          xynorm(2,i)=round(xynorm(2,i)*(ff(2)-ff(1)) + ff(1)
     +                     ,int(valgra(ptnx)))
          xynorm(2,i)=min(xynorm(2,i),ff(2))
          xynorm(3,i)=(xynorm(3,i)-f(3))/(f(4)-f(3))
          xynorm(3,i)=round(xynorm(3,i)*(ff(4)-ff(3)) + ff(3)
     +                     ,int(valgra(ptny)))
          xynorm(3,i)=max(xynorm(3,i),ff(3))
          xynorm(4,i)=(xynorm(4,i)-f(3))/(f(4)-f(3))
          xynorm(4,i)=round(xynorm(4,i)*(ff(4)-ff(3)) + ff(3)
     +                     ,int(valgra(ptny)))
          xynorm(4,i)=min(xynorm(4,i),ff(4))
          call prpbut(xycm(1,ptf),i)
        enddo
        do i=1,4
          f(i)=ff(i)         ! ancienne = nouvelle
        enddo
        fcm(1)=xycm(1,ptf)+f(1)*(xycm(2,ptf)-xycm(1,ptf))     ! fenetre utilisateur en cm.
        fcm(2)=xycm(1,ptf)+f(2)*(xycm(2,ptf)-xycm(1,ptf))
        fcm(3)=xycm(3,ptf)+f(3)*(xycm(4,ptf)-xycm(3,ptf))
        fcm(4)=xycm(3,ptf)+f(4)*(xycm(4,ptf)-xycm(3,ptf))
        pstack=0
      return
   43 continue
c     <nom_is_ok>
        if(linput.gt.0)then
           action=0
        else
           action=1
        endif
      return
      end
