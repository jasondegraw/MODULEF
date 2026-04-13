      subroutine edit_iso(ptbut)    
      integer ptbut
c     actions d'edition des isovaleurs
       include 'td2d.ins'
       include 'lgparam.ins'
      external ptccod,pticod
      integer ptccod,pticod
      external lgqnu
      real lgqnu
c==================================================================================
      integer typbt,icod,lcod,litm,rflxx
      character*132 cod,itm
      logical onof,desbt,afic
      real valgr
      integer i,j,k,pteiso,mini,colfnd,coltxt,status
      real xyc(4),mxy(4),dx,dd,yc,alph,invn
      integer iv(mxsktx)  ! indice de la valeur 
      integer sv(mxsktx)  ! -1 ou 1 selon a droite ou a gauche de la valeur iv 
      integer ic(mxsktx)  ! indice de la couleur 
      integer sc(mxsktx)  ! -1 ou 1 selon a droite ou a gauche de la couleur ic 
      real    va(mxsktx)     ! valeurs du clique 

      if(fmark.le.0)then
        call instxt(outfil,
     +       'ERREUR: EDIT_ISO: PAS DE FENETRE MARQUEE: ABANDON')       #FR
c    +       'ERREUR: EDIT_ISO: NO MARKED WINDOW. WE LEAVE')            #GB
        call afftxt(outfil)
        call dring
        return
      endif
       
      if(ptbiso.le.0)then ! on n'a pas cliquer avant sur un bouton des isovaleurs 
        return
      endif
      call inqbut(ptbiso,typbt,cod,lcod,icod,itm,litm,valgr
     +             ,onof,desbt,afic,rflxx)

      pteiso=ptccod('ecran_iso')
      call inqxbt(pteiso,xyc) !extremas de l'ecran de control des iso 
      call  colbut(pteiso,colfnd,coltxt)
      dx=vmaso(fmark)-vmiso(fmark)
      if(dx.eq.0.)dx=max(1.,abs(vmiso(fmark)))  ! cas d'une seule valeur 
      mxy(1)=vmiso(fmark)-(pmarg+marg)*dx
      mxy(2)=vmaso(fmark)+pmarg*dx
      mxy(3)=-2.
      mxy(4)=nbbase(fmark)+1
      call fentr2(xyc(1),xyc(2),xyc(3),xyc(4))
      call masqu2(mxy(1),mxy(2),mxy(3),mxy(4))
      do i=1,ptiso
c       converti coordonnees fentr2 ---> masqu2 (utilisateur)
        call posit(stkiso(1,i),stkiso(2,i),va(i),yc,1)
c        print*,i,'      va=',va(i),' yc=',yc
c       recherche de l'index pour les valeurs  du clique
        if(va(i).le.vmiso(fmark))then
          iv(i)=1
          sv(i)=-1
          va(i)=vmiso(fmark)
        elseif(va(i).ge.vmaso(fmark))then
          iv(i)=nbvals(fmark)
          sv(i)=1
          va(i)=vmaso(fmark)
        else
c         recherche de la valeur la plus proche
          dd=infini
          do j=1,nbvals(fmark)
            dx=va(i)-valbas(j,fmark)
            if(dd.gt.abs(dx))then
             dd=abs(dx)
             iv(i)=j
             sv(i)=sign(1.,dx)
           endif
          enddo
        endif
        ic(i)=max(1,min(nbbase(fmark),nint(yc) ))  ! index couleur du clique 
        sc(i)=sign(1.,yc-ic(i))  
c        print*,'      iv=',iv(i),' sv=',sv(i),' ic=',ic(i),' sc=',sc(i)
      enddo
c     execution de l'ordre
      if(ptbut.eq.ptin)then ! input de texte: edition de raison ou densite 
c        ==============
        if(ltext.le.0)then
          text(1:1)='0'
          ltext=1
        endif
c        print*,'texte="',text(1:ltext),'"'
        status=ok
        valgr=lgqnu(text(1:ltext),status,outfil)
c        print*,'edit_iso:valeur:',valgr
        if(yc.gt.-1.5.and.yc.lt.-1.)then
          call instxt(outfil,'Edition de la raison')                    #FR
c         call instxt(outfil,'Ratio editing ')                          #GB
          if(sv(1).lt.0)then
            iv(1)=max(1,iv(1)-1)
          endif
          raibas(iv(1),fmark)=min(max(valgr,0.1),5.)
          if(tracet.ne.0)then
            write(tracet,*)'with isovalue ratio ',raibas(1,fmark)
     +                  ,(' , ',raibas(i,fmark),i=2,nbvals(fmark)-1)
          endif
        elseif(yc.gt.-2.and.yc.lt.-1.5)then
          call instxt(outfil,'Edition de la densite')                   #FR
c         call instxt(outfil,'Density Editing')                         #GB
          if(sv(1).lt.0)then
            iv(1)=max(1,iv(1)-1)
          endif
          invn=1./nbiso(fmark)
          valgr=min(max(invn,0.01*valgr),1.-invn*nbvals(fmark) )
          alph=(1.-valgr)/(1.-denbas(iv(1),fmark))
          do i=1,nbvals(fmark)
            denbas(i,fmark)=denbas(i,fmark)*alph
          enddo
          denbas(iv(1),fmark)=valgr
          if(tracet.ne.0)then
            write(tracet,*)'with isovalue density ',denbas(1,fmark)
     +                  ,(' , ',denbas(i,fmark),i=2,nbvals(fmark)-1)
          endif
        else if(yc.gt.-1..and.yc.lt.0.)then
          call instxt(outfil,'Edition valeur')                          #FR
c         call instxt(outfil,'Value Editing')                           #GB
c         on peu modifier les valeurs des extremitees
          if(iv(1).eq.1)then   ! si extremite inf 
            vmiso(fmark)=min(valbas(iv(1)+1,fmark),valgr)
            if(nbiso(fmark).eq.0)then 
              vmaso(fmark)=vmiso(fmark)
            endif
            valbas(iv(1),fmark)=vmiso(fmark)
          elseif(iv(1).eq.nbvals(fmark))then ! si extremite sup 
            vmaso(fmark)=max(valbas(iv(1)-1,fmark),valgr)
            if(nbiso(fmark).eq.0)then 
              vmiso(fmark)=vmaso(fmark)
            endif
            valbas(iv(1),fmark)=vmaso(fmark)
          else
            valbas(iv(1),fmark)=min(valbas(iv(1)+1,fmark)
     +                         ,max(valbas(iv(1)-1,fmark)
     +                         ,valgr
     +                          ))
          endif
          if(tracet.ne.0)then
            write(tracet,*)'with isovalue from ',valbas(1,fmark)
     +                       ,' to ',valbas(nbvals(fmark),fmark)
            write(tracet,*)'with isovalue at ',valbas(2,fmark)
     +                 ,(' , ',valbas(i,fmark),i=3,nbvals(fmark)-1)
          endif
        else
          call instxt(outfil,'Vous avez clique n''importe ou')          #FR
c         call instxt(outfil,'Wrong click')                             #GB
          call afftxt(outfil)
          ptiso=0
          return
        endif
        call afftxt(outfil)
        ptiso=0
        call ctrl_iso
        return
      endif
      if(icod.eq.fondre_v_iso)then !pour une valeur donnee: fondre en couleurs 
c       ======================
        if(sv(1).gt.0)then
          ncobas(2,iv(1),fmark)=ncobas(1,iv(1),fmark)
        else
          ncobas(1,iv(1),fmark)=ncobas(2,iv(1),fmark)
        endif
      elseif(icod.eq.modifier_v_iso)then !bouger 1 extremite
c           ======================
c       on peu modifier les valeurs des extremitees
        if(iv(1).eq.1)then   ! si extremite inf 
          vmiso(fmark)=min(valbas(iv(1)+1,fmark),va(2))
          if(nbiso(fmark).eq.0)then 
            vmaso(fmark)=vmiso(fmark)
          endif
          valbas(iv(1),fmark)=vmiso(fmark)
        elseif(iv(1).eq.nbvals(fmark))then ! si extremite sup 
          vmaso(fmark)=max(valbas(iv(1)-1,fmark),va(2))
          if(nbiso(fmark).eq.0)then 
            vmiso(fmark)=vmaso(fmark)
          endif
          valbas(iv(1),fmark)=vmaso(fmark)
        else
          valbas(iv(1),fmark)=min(valbas(iv(1)+1,fmark)
     +                       ,max(valbas(iv(1)-1,fmark)
     +                       ,va(2)
     +                          ))
        endif
        if(sv(1).gt.0)then  ! 1ere designation a droite
          ncobas(2,iv(1),fmark)=ic(2)
        else                ! 1ere designation a gauche
          ncobas(1,iv(1),fmark)=ic(2)
        endif
        if(sviso(fmark).eq.volumes_iso)then
          ncobas(1,iv(1),fmark)=ic(2)
          ncobas(2,iv(1),fmark)=ic(2)
        endif
        if(filiso(fmark).eq.traits_iso.or.nbcolo.le.8
     +  .or.sviso(fmark).eq.volumes_iso)then
          call instxt(outfil,'On trace une courbe de reponse continue') #FR
c         call instxt(outfil,'We draw a continue response curve')       #GB
          call instxt(outfil,'car: traits | volumes | nbcolo<8')
          call afftxt(outfil)
        endif
        if(tracet.ne.0)then
            write(tracet,*)'with isovalue from ',valbas(1,fmark)
     +                       ,' to ',valbas(nbvals(fmark),fmark)
            write(tracet,*)'with isovalue at ',valbas(2,fmark)
     +                 ,(' , ',valbas(i,fmark),i=3,nbvals(fmark)-1)
        endif
      elseif(icod.eq.ajouter_v_iso)then !inserer une valeur 
c           =======================
        if(nbvals(fmark).ge.maxocc)then
          call instxt(outfil,'Plus de place pour les valeurs')          #FR
c         call instxt(outfil,'No more room for values')                 #GB
          call afftxt(outfil)
          call dring
          return
        endif
        if( (iv(1).eq.1.and.sv(1).eq.-1))then
          call instxt(outfil,'Ajout extremitee inferieure')             #FR
c         call instxt(outfil,'Add before first')                        #GB
          call afftxt(outfil)
          call dring
          vmiso(fmark)=min(va(1),vmaso(fmark))
        elseif((iv(1).eq.nbvals(fmark).and.sv(1).eq.1))then
          call instxt(outfil,'Ajout extremitee superieure')             #FR
c         call instxt(outfil,'Add after last')                          #GB
          call afftxt(outfil)
          call dring
          vmaso(fmark)=max(va(1),vmiso(fmark))
        endif
        if(sv(1).lt.0)then
          mini=iv(1)
        else
          mini=iv(1)+1
        endif
c        print*,'   mini=',mini,' nbvals=',nbvals(fmark)
        do i=nbvals(fmark),mini,-1
          valbas(i+1,fmark)=valbas(i,fmark)
          do j=1,2
            ncobas(j,i+1,fmark)=ncobas(j,i,fmark)
          enddo
        enddo
        ncobas(1,mini,fmark)=ic(1)
        ncobas(2,mini,fmark)=ic(1)
cx        valbas(mini,fmark)=min(valbas(mini+1,fmark)
cx     +                         ,max(valbas(mini-1,fmark),va(1)
cx     +                           ))
        valbas(mini,fmark)=va(1)
        nbvals(fmark)=nbvals(fmark)+1
        nbiso(fmark)=min(max(nbiso(fmark),nbvals(fmark)-1),maxiso)
        call valcur(pticod(nb_isos),float(nbiso(fmark)))
        if(tracet.ne.0)then
            write(tracet,*)'with isovalue from ',valbas(1,fmark)
     +                       ,' to ',valbas(nbvals(fmark),fmark)
            write(tracet,*)'with isovalue at ',valbas(2,fmark)
     +                 ,(' , ',valbas(i,fmark),i=3,nbvals(fmark)-1)
        endif
      elseif(icod.eq.suprimer_v_iso)then !suprimer une valeur
c           ========================
        if(nbvals(fmark).le.1)then
          call instxt(outfil,'Il ne reste que 1 valeur')                #FR
c         call instxt(outfil,'Only one value remaining')                #GB
          call afftxt(outfil)
          call dring
          return
        endif
        if(iv(1).eq.1)then
          call instxt(outfil,'Supression extremitee inferieure')        #FR
c         call instxt(outfil,'Supress first')                           #GB
          call afftxt(outfil)
          call dring
          vmiso(fmark)=min(valbas(iv(1)+1,fmark),valgr)
        elseif(iv(1).eq.nbvals(fmark))then
          call instxt(outfil,'Supression extremitee superieure')        #FR
c         call instxt(outfil,'Supress last')                            #GB
          call afftxt(outfil)
          call dring
          vmaso(fmark)=max(valbas(iv(1)-1,fmark),valgr)
        endif
        do i=iv(1),nbvals(fmark)-1
          valbas(i,fmark)=valbas(i+1,fmark)
          do j=1,2
            ncobas(j,i,fmark)=ncobas(j,i+1,fmark)
          enddo
        enddo
        nbvals(fmark)=nbvals(fmark)-1
        if(tracet.ne.0)then
            write(tracet,*)'with isovalue from ',valbas(1,fmark)
     +                       ,' to ',valbas(nbvals(fmark),fmark)
            write(tracet,*)'with isovalue at ',valbas(2,fmark)
     +                 ,(' , ',valbas(i,fmark),i=3,nbvals(fmark)-1)
        endif
      elseif(icod.eq.suprimer_c_iso)then !suprimer une couleur 
c           ========================
        if(nbbase(fmark).le.2)then
          call instxt(outfil,'Il ne reste que 2 couleurs')              #FR
c         call instxt(outfil,'Only two colors remaining')               #GB
          call afftxt(outfil)
          call dring
          return
        endif
        do i=ic(1),nbbase(fmark)
          do k=1,3
            colbas(k,i,fmark)=colbas(k,i+1,fmark)
          enddo
        enddo
        do i=1,nbvals(fmark)
          do j=1,2
            if(ncobas(j,i,fmark).ge.ic(1))then
              ncobas(j,i,fmark)=max(1,ncobas(j,i,fmark)-1)
            endif
          enddo
        enddo
        nbbase(fmark)=nbbase(fmark)-1
        if(tracet.ne.0)then
            write(tracet,*)'with isovalue from ',valbas(1,fmark)
     +                       ,' to ',valbas(nbvals(fmark),fmark)
            write(tracet,*)'with isovalue at ',valbas(2,fmark)
     +                 ,(' , ',valbas(i,fmark),i=3,nbvals(fmark)-1)
        endif
      elseif(icod.eq.ajouter_c_iso)then !inserer une couleur 
c           =======================
        if(nbbase(fmark).ge.maxocc)then
          call instxt(outfil,'Plus de place pour les couleurs')         #FR
c         call instxt(outfil,'No more room for colors')                 #GB
          call afftxt(outfil)
          call dring
          return
        endif
        if(sc(1).gt.0)then
          ic(1)=ic(1)+1
        endif
c        print*,'ic=',ic(1),' nbbase=',nbbase(fmark)
        do i=nbbase(fmark),ic(1),-1
          do k=1,3
            colbas(k,i+1,fmark)=colbas(k,i,fmark)
          enddo
        enddo
        nbbase(fmark)=nbbase(fmark)+1
        if(ic(1).eq.1)then
          do k=1,3
            colbas(k,ic(1),fmark)=0.5*colbas(k,ic(1)+1,fmark)
          enddo
        elseif(ic(1).eq.nbbase(fmark))then
          do k=1,3
            colbas(k,ic(1),fmark)=0.5*(colbas(k,ic(1)-1,fmark)+1.)
          enddo
        else
          do k=1,3
            colbas(k,ic(1),fmark)=
     +             0.5*(colbas(k,ic(1)-1,fmark)+colbas(k,ic(1)+1,fmark))
          enddo
        endif
        odrbas(ic(1),fmark)=9
        do i=1,nbvals(fmark)
          do j=1,2
            if(ncobas(j,i,fmark).ge.ic(1))then
              ncobas(j,i,fmark)=ncobas(j,i,fmark)+1
            endif
          enddo
        enddo
        if(tracet.ne.0)then
          write(tracet,*)'with isovalue color ',k,' =',colors(1,k)
     +                             ,(' , ',colors(j,k),j=2,3)
        endif
      elseif(icod.eq.modifier_c_iso)then  ! modifier une couleur de base
c           ========================
        k=odrbas(ic(1),fmark)
        call couleur(colors(1,k),colors(2,k),colors(3,k),
     +               outfil,'fmenus')
        if(tracet.ne.0)then
          write(tracet,*)'with isovalue color ',k,' =',colors(1,k)
     +                             ,(' , ',colors(j,k),j=2,3)
        endif
        call ini_coul   ! reinitialise la table de couleurs
        call initbas(fmark,1) ! init partielle des bases    
      endif

      ptiso=0
c      print*,'nbvals=',nbvals(fmark),' nbbase=',nbbase(fmark)
      call ctrl_iso
      end
