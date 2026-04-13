      subroutine initbas(ptf,kordre)
      integer ptf,kordre
      include 'td2d.ins'    
c  but : initialiser les couleurs de base correspondant au spectre
c        kordre=0 init totale
c        kordre=1 init partielle
c  entree :
c  ------
c      ptf  : pointeur sur fenetre
c  sortie :
c  ------
c      colbas  : tableau des rvb des couleurs de base initialisees
c      ncobas  : tableau des doublets des numeros des couleurs de base initialisees
c      valbas  : valeurs associees entre vmiso et vmaso
c      denbas  : densite des isovaleurs entre valbas(i,*) et valbas(i+1,*)
c      raibas  : raison des isovaleurs entre valbas(i,*) et valbas(i+1,*)
c      nbbase  : nombre de colbas
      external pticod
      integer  pticod
c========================================================================================
      integer i,k,spectr
      real dv
       
      if(ptf.le.0)return
      if(kordre.eq.0)then
        spectr=spciso
        if(spectr.eq.standard_iso)then
          nbbase(ptf) = 6
          odrbas(1,ptf)=blue 
          odrbas(2,ptf)=cya
          odrbas(3,ptf)=green
          odrbas(4,ptf)=yellow
          odrbas(5,ptf)=red
          odrbas(6,ptf)=white
        elseif(spectr.eq.arc_en_ciel_iso)then
          nbbase(ptf) = 7
          odrbas(1,ptf)=magen
          odrbas(2,ptf)=blue
          odrbas(3,ptf)=cya
          odrbas(4,ptf)=green
          odrbas(5,ptf)=yellow
          odrbas(6,ptf)=red
          odrbas(7,ptf)=white
        elseif(spectr.eq.thermique_iso)then
          nbbase(ptf)= 7
          odrbas(1,ptf)=dblue
          odrbas(2,ptf)=blue
          odrbas(3,ptf)=magen
          odrbas(4,ptf)=red
          odrbas(5,ptf)=yellow
          odrbas(6,ptf)=white
          odrbas(7,ptf)=green
        elseif(spectr.eq.maxi_iso)then
          nbbase(ptf)= 8
          odrbas(1,ptf)=magen
          odrbas(2,ptf)=blue
          odrbas(3,ptf)=cya
          odrbas(4,ptf)=green
          odrbas(5,ptf)=yellow
          odrbas(6,ptf)=red
          odrbas(7,ptf)=white
          odrbas(8,ptf)=grey
        elseif(spectr.eq.noir_blanc_iso)then
          nbbase(ptf)=6
          odrbas(1,ptf)=black
          odrbas(2,ptf)=grey_c
          odrbas(3,ptf)=grey
          odrbas(4,ptf)=grey_s
          odrbas(5,ptf)=white
          odrbas(6,ptf)=red
        elseif(spectr.eq.geo_iso)then
          nbbase(ptf)= 8
          odrbas(1,ptf)=dblue
          odrbas(2,ptf)=blue
          odrbas(3,ptf)=cya
          odrbas(4,ptf)=green
          odrbas(5,ptf)=yellow
          odrbas(6,ptf)=red
          odrbas(7,ptf)=white
          odrbas(8,ptf)=black
        endif
      endif
      do i=1,nbbase(ptf)
        if(nbcolo.gt.8)then
          do k=1,3
            colbas(k,i,ptf)=colors(k,odrbas(i,ptf))
          enddo
        else
          do k=1,3
            colbas(k,i,ptf)=1.
          enddo
        endif
        if(kordre.eq.0)then
          ncobas(1,i,ptf)=i    ! continuite  de la courbe
          ncobas(2,i,ptf)=i
        endif
      enddo
      if(kordre.eq.1)then  ! si init partielle
        return
      endif
c     initialisation des valeurs ( equi-reparties la derniere couleur est reservee )
      nbvals(ptf)=nbbase(ptf)-1
      dv=(vmaso(ptf)-vmiso(ptf))/(nbvals(ptf)-1)
      do i=1,nbvals(ptf)
        valbas(i,ptf)=vmiso(ptf)+(i-1)*dv
        raibas(i,ptf)=1. ! raison de 1. 
        denbas(i,ptf)=1./(nbvals(ptf)-1)
      enddo
      if(nbiso(ptf).lt.nbvals(ptf).or.nbiso(ptf).gt.maxiso)then
        nbiso(ptf)=5*(nbvals(ptf)-1) ! 5 par interval 
      endif
cx      call valcur(pticod(nb_isos),float(nbiso(ptf)))
      end
