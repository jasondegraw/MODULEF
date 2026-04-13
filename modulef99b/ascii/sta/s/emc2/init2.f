      logical function init2 (iinit)
      integer iinit
c      
c     initialisation de la position des menus et fenetres
c      si 
c
      include 'emc2_commons.ins'
c
       integer i,j,numn,nbcara
       integer ccc1,ccc2,ccc3,ccc4,ccc5
       real screen(4),screen1(4),dx,dy,xmin,ymin,rrr,vvv,bbb,sss
c    --- on sauve la taille de l'ecran
       save screen 
c      taille des menus
       real dxmn2,dxmn3
       real dymn1,dymn4,dymn2,dyresv,dycalc,marge
c      les tailles suivantes sont en % de la taille de l'ecran
       parameter (dxmn2=10.
     +           ,dxmn3=10.
     +           ,dymn4=8.
     +           ,dymn1=5.
     +           ,dymn2=30.
     +           ,dyresv=8.
     +           ,dycalc=4.
     +           ,marge =0.5
     +  )
      
c
c     init des contenu des menus
c     dyresv= hauteur de la zone reservee ( affichage etat + ligne scrat
c     dymn1 = hauteur menu designation          (1)
c     dymn2 = hauteur menu gestion ecran        (2)
c     dxmn2 = largeur menu gestion ecran        (2)
c     dxmn3 = largeur menu generalites          (3)
c     dymn4 = hauteur menu application          (4,5,6,7)
c     dycalc= hauteur fenetre valeur calculette (mxmenu-2)
c     marge = petite marge autour les fenetres
      init2 = .false.
      if(iinit.ne.0) then
        call szscrn(screen1(1),screen1(2),screen1(3),screen1(4))
        if( abs(screen1(1)-screen(1)) +
     +      abs(screen1(2)-screen(2)) +
     +      abs(screen1(3)-screen(3)) +
     +      abs(screen1(4)-screen(4)) .eq.0. )           return
      endif
      call ligh3(-1,-1,fond)
      call inqcol(rrr,vvv,bbb)
      sss = rrr+vvv+bbb
      if(sss.gt. 0.5) then
c       fond clair
        ccc1 = rouges
        ccc2 = bleus
        ccc3 = verts
        ccc4 = magens
        ccc5 = cyans
        coloro=rouges
        colove=verts
      else
c       fond sombre
        ccc1 = rougec
        ccc2 = jaune 
        ccc3 = magenc
        ccc4 = cyanc
        ccc5 = vertc
        coloro=rouge
        colove=vert
      endif

      call szscrn(screen(1),screen(2),screen(3),screen(4))
      init2 = .true.
      if(iinit.eq.0)         call inimn 
         nbcara=len(txcase(1,1))+3
         do 1 i=1,mxmenu
          szchmn(i) = 1
          do 1 j=1,4
1         fmenu(j,i)=0.
c     demande de la taille de l'ecran
c     ecran en %
      ecran(1)=0.
      ecran(2)=100.
      ecran(3)=0.
      ecran(4)=100.
 
 
c     fenetre reservee
      reserv(1)=ecran(1)+marge
      reserv(2)=ecran(2)-marge
      reserv(3)=ecran(3)+marge
      reserv(4)=ecran(3)+dyresv-marge
      colore(2)= ccc2
      colore(1)= pafond
 
c     definition de l'ecran
      ecran(3)=ecran(3)+dyresv
      ecran(1)=ecran(1)
      ecran(2)=ecran(2)-marge
      ecran(3)=ecran(3)
      ecran(4)=ecran(4)
      coloec=pafond
 
 
c                 ---------  menu 1 (types a designer) --------
c     en bas
      numn=1
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=ecran(2)-marge
      fmenu(3,numn)=ecran(3)+marge
      fmenu(4,numn)=ecran(3)+dymn1
      colomn(numn)= ccc3
      szchmn(numn) = cmenu(2,numn)*13
 
c                 ---------  menu 2 (gestion ecran)
c     a droite
      numn=2
      fmenu(1,numn)=ecran(2)-dxmn2-marge
      fmenu(2,numn)=fmenu(1,numn)+dxmn2
      fmenu(3,numn)=ecran(4)-dymn4-dymn2-marge-marge
      fmenu(4,numn)=ecran(4)-dymn4-marge-marge
      colomn(numn)= ccc4
      szchmn(numn) = cmenu(2,numn)*15
 
c                 ---------  menu 3 (generalitees)
c     a gauche
      numn=3
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=fmenu(1,numn)+dxmn3
      fmenu(3,numn)=fmenu(4,1)+marge
      fmenu(4,numn)=ecran(4)-dymn4-marge-marge
      colomn(numn)= ccc5
      szchmn(numn) = cmenu(2,numn)*15
 
c                  ---------  menu 4 (construction) --------
c     en haut
      numn=4
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=ecran(2)-marge
      fmenu(3,numn)=ecran(4)-dymn4-marge
      fmenu(4,numn)=fmenu(3,numn)+dymn4
      colomn(numn)=pafond
      szchmn(numn) = cmenu(2,numn)*14
 
c                  ---------  menu 5 (application 1 ) --------
c     en haut
      numn=5
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=ecran(2)-marge
      fmenu(3,numn)=ecran(4)-dymn4-marge
      fmenu(4,numn)=fmenu(3,numn)+dymn4
      colomn(numn)=pafond
      szchmn(numn) = cmenu(2,numn)*14
 
c                  ---------  menu 6 (application 2 ) --------
c     en haut
      numn=6
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=ecran(2)-marge
      fmenu(3,numn)=ecran(4)-dymn4-marge
      fmenu(4,numn)=fmenu(3,numn)+dymn4
      colomn(numn)=pafond
      szchmn(numn) = cmenu(2,numn)*14
 
c                  ---------  menu 7 (application 3 ) --------
c     en haut
      numn=7
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=ecran(2)-marge
      fmenu(3,numn)=ecran(4)-dymn4-marge
      fmenu(4,numn)=fmenu(3,numn)+dymn4
      colomn(numn)=pafond
      szchmn(numn) = cmenu(2,numn)*15
 
c                 ---------  menu designation maillage (mxmenu-4)-------
c     en bas
      numn=mxmenu-4
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=ecran(2)-marge
      fmenu(3,numn)=ecran(3)+marge
      fmenu(4,numn)=ecran(3)+dymn1
      colomn(numn)= ccc3
      szchmn(numn) = cmenu(2,numn)*14
 
 
c                 ---------  menu designation (suite pour hecht)   (mxme
c     en bas
      numn=mxmenu-3
      fmenu(1,numn)=ecran(1)+marge
      fmenu(2,numn)=ecran(2)-marge
      fmenu(3,numn)=ecran(3)+marge
      fmenu(4,numn)=ecran(3)+dymn1
      colomn(numn)= ccc3
      szchmn(numn) = cmenu(2,numn)*14
 
c                 ---------  fenetre de la valeur de la calculette (mxne
c     a droite sous menu2
      numn=mxmenu-2
      fmenu(1,numn)=ecran(2)-dxmn2-marge
      fmenu(2,numn)=fmenu(1,numn)+dxmn2
      fmenu(3,numn)=fmenu(3,2)-marge-dycalc
      fmenu(4,numn)=fmenu(3,2)-marge
      colomn(numn)= ccc2
      szchmn(numn) = cmenu(2,numn)*13
 
c                 ---------  menu mxmenu-1   (calculette partie fonction
c     a droite sous menu2
      numn=mxmenu-1
      fmenu(1,numn)=ecran(2)-dxmn2-marge
      fmenu(2,numn)=fmenu(1,numn)+dxmn2
      fmenu(3,numn)=fmenu(4,1)+marge
      fmenu(4,numn)=fmenu(3,mxmenu-2)-marge
      colomn(numn)= ccc3
      szchmn(numn) = 7*cmenu(2,numn)
 
c                 ---------  menu mxmenu     (calculette partie numeriqu
c     a droite sous menu2
      numn=mxmenu
      fmenu(1,numn)=ecran(2)-dxmn2-marge
      fmenu(2,numn)=fmenu(1,numn)+dxmn2
      fmenu(3,numn)=fmenu(4,1)+marge
      fmenu(4,numn)=fmenu(3,mxmenu-2)-marge
      colomn(numn)= ccc3
      szchmn(numn) = 5*cmenu(2,numn)
 
 
 
c     fenetre de travail
      fentre(1)=fmenu(2,3)+marge
      fentre(2)=fmenu(1,2)-marge
      fentre(3)=fmenu(4,1)+marge
      fentre(4)=fmenu(3,4)-marge
      colofe= ccc2
 
c     calcule en c.m. des fenetres qui etaient definies en % de l'ecran
      dx=(screen(2)-screen(1))/100.
      dy=(screen(4)-screen(3))/100.
      xmin=screen(1)
      ymin=screen(3)
 
      do 98 i=1,2
        ecran(i)=xmin+dx*ecran(i)
        reserv(i)=xmin+dx*reserv(i)
        fentre(i)=xmin+dx*fentre(i)
        do 97 j=1,mxmenu
          fmenu(i,j)=xmin+dx*fmenu(i,j)
97      continue
98    continue

      do 96 i=3,4
        ecran(i)=ymin+dy*ecran(i)
        reserv(i)=ymin+dy*reserv(i)
        fentre(i)=ymin+dy*fentre(i)
        do 95 j=1,mxmenu
          fmenu(i,j)=ymin+dy*fmenu(i,j)
95      continue
96    continue
 
c     masque de travail initial centre en (0,0)
      masque(1)=-(fentre(2)-fentre(1))*.5
      masque(2)= (fentre(2)-fentre(1))*.5
      masque(3)=-(fentre(4)-fentre(3))*.5
      masque(4)= (fentre(4)-fentre(3))*.5
      
c     activation des menus et calcul de la taille des caracteres en cm
      do 88 i=1,mxmenu
        szchmn(i)=(fmenu(2,i)-fmenu(1,i))/max(szchmn(i),0.01)
88    continue
      if(iinit.eq.0) then 
       do 99 i=1,mxmenu
        acmenu(i)=.false.
99     continue
c       gestion ecran
       acmenu(2)=.true.
c       generalitees
       acmenu(3)=.true.
c      calculette numerique
       acmenu(mxmenu)=.true.
      endif
      end
