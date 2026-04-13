      subroutine initialisat
      include 'td2d.ins'
      external rinfo
      real rinfo
c=======================================================================
      integer i

      norple=.true.  ! presentation de l'ecran NORMALE 
      gstbut=.true. ! gestion de l'ecran par boutons et touches
      stere=.false.  ! pas de STEREO 
      in_soft=.false.   ! pas dans soft_copy
      if(.not.existc)then   ! si il n'y a pas de curseur
        in_soft=.true.   ! presentation idem soft_copy
      endif
      infini=rinfo('GRAND')
      freocc= 1  ! init des occurences 
      do i=1,maxocc  !free liste des occurences d'objets
        nxtocc(i)=i+1
      enddo
      nxtocc(maxocc)=0 !fin de liste des occurences 
      do i=1,maxobj
        lnamobj(i)=0  ! nom de longueur nulle = objet inexistant 
      enddo
      do i=1,maxfen
        etafen(i)=detrui
      enddo
      level=0
      tete_liste=0  ! tete liste de valeurs
      size_liste=0
c     initialisation de visu3d
      call ini_visu3d(0)
c     initialisation des decorations
      do i=1,mxcomm
        lkcomm(i)=i+1
        chcomm(i)=ctext ! choix de decoration: texte 
      enddo
      lkcomm(mxcomm)=0
      frcomm=1     ! tete free liste 
      call modif_ecran   ! empile 'menus' 
c     mask31
      do i=0,30
        mask(i)=2**i
        nmask(i)=not(mask(i))
      enddo
      affichage=oui
      end
