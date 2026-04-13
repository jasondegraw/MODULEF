      subroutine creer_fen(n,px1,py1,px2,py2)
      integer n          ! si =0 on cree  elseif !=0 on cree ou on modifie
      real px1,py1,px2,py2   ! en % de l'ecran
      include 'td2d.ins'
c ======================================================================
      external zfndtc,zlintm
      integer zfndtc
      logical zlintm
      integer coltxt,colfnd
      integer i,j,nu
      real dv,x1,y1,x2,y2
          
c     print*,'CREER_FEN ',n,x1,y1,x2,y2,' en %'
c     conversion en c.m.
      x1=px1*(ecran(2)-ecran(1))+ecran(1)        
      y1=py1*(ecran(4)-ecran(3))+ecran(3)  
      x2=px2*(ecran(2)-ecran(1))+ecran(1)        
      y2=py2*(ecran(4)-ecran(3))+ecran(3)  
      nu=n
      if(n.eq.0)then
        do i=1,maxfen ! recherche fenetre libre 
          if(etafen(i).eq.detrui)then
            level=level+1
            stkfen(level)=i
            goto 1
          endif
        enddo
        call instxt(outfil,'CREER_FEN:Il n''y plus de fenetre de libre')#FR
c       call instxt(outfil,'CREER_FEN:No more room for windows')        #GB
        call afftxt(outfil)
        return
      elseif(n.gt.0.and.n.le.maxfen)then  ! numero de fenetre impose
        i=n
        if(etafen(n).eq.detrui)then  ! si elle etait libre
          level=level+1
          stkfen(level)=i
          nu=0
        endif
      else
        call instxt(outfil,'CREER_FEN: Numero de fenetre aberrant!')    #FR
c       call instxt(outfil,'CREER_FEN: Wrong window number!')           #GB
        call afftxt(outfil)
        call dring
        print*,'CREER_FEN: Numero de fenetre aberrant!',n           
        return
      endif 
1     continue
      if(fmark.le.0)fmark=i ! si c'est la seule fenetre on la marque
      etafen(i)=allume
      f(1,i)=min(x1,x2)
      f(2,i)=max(x1,x2)
      f(3,i)=min(y1,y2)
      f(4,i)=max(y1,y2)
      rf(1,i)=(f(1,i)-ecran(1))/(ecran(2)-ecran(1))
      rf(2,i)=(f(2,i)-ecran(1))/(ecran(2)-ecran(1))
      rf(3,i)=(f(3,i)-ecran(3))/(ecran(4)-ecran(3))
      rf(4,i)=(f(4,i)-ecran(3))/(ecran(4)-ecran(3))
c         PARAMETRES PAR DEFAUT........
      if(nu.eq.0)then
        dimfen(i)=3 ! objets en 3 D 
        do j=1,3
          pobs(j,i)=10.
          pvu(j,i)=0.
        enddo
        alpha(i)=0.2
        verti(i)=3
        masque(1,i)=0.
        masque(2,i)=1.
        masque(3,i)=0.
        masque(4,i)=1.
        masque(5,i)=1.e-12
        masque(6,i)=1.e+13
        ptocc(i)=0   ! pas d'occurence d'objets 
        adcomm(i)=0  ! pas de decoration
c         COMMENT_VOIR
        surnd(i)=.false. ! pas de cube englobant
        shrink(i)=0.
        vshrnk(i)=0.
        coplan(i)=0.
        qvoir(i)=faces_vues
        drwtra(i)=continue
cx        colfac(i)=zfndtc(0.,0.,0.,r,v,b,nbcolo)
        call colbut(ptecran,colfnd,coltxt)
        colfac(i)=colfnd
        coltrt(i)=coltxt
        itrsdb(1,i)=no_interprete
        itrsdb(2,i)=no_interprete
        itrsdb(3,i)=no_interprete
        filtref(1,i)=tous   ! on voit toutes les references 
        filtref(2,i)=fin 
        typtra(i)=aucun
        numtra(1,i)=noeuds
        numtra(2,i)=noeuds
c         ISOVALEUR
        drwiso(i)=continue
        vmiso(i)=0.  
        vmaso(i)=1. 
        filiso(i)=remplies_iso
        sviso(i)=surfaces_iso
        if(zlintm(r,v,b,nbcolo))then ! gris
          spciso=maxi_iso
          rvbiso(i)=rvb
        else
          spciso=standard_iso
          rvbiso(i)=hsl
        endif
cx        dv=(vmaso(i)-vmiso(i))/(nbvals(i)-1)
cx        do j=1,nbvals(i)
cx          valbas(j,i)=vmiso(i)+(j-1)*dv
cx        enddo
        nbvals(i)=0
        nbiso(i)=0
        call initbas(i,0)
        call qcoiso(i)
c         DEFORMEE
        drwdef(i)=pointille
        cofdef(i)=1.
        echdef(i)=0
c         VECTEUR
        drwvct(i)=continue
        cofvct(i)=1.
        echvct(i)=0  ! 10**0=1
        typvct(i)=normale
        crivct(i)=.false.
        vnblgc(i)=0
        coflgv(i)=1.
        echlgv(i)=0  ! 10**0=1
c         TENSEUR
        drwtsr(i)=continue
        coftsr(i)=1.
        echtsr(i)=0  ! 10**0=1
        typtsr(i)=normale
        critsr(i)=.false.
        tnblgc(i)=0
        coflgt(i)=1.
        echlgt(i)=0  ! 10**0=1
c         PLAN DE COUPE:
        planco(1,i)=pobs(1,i)-pvu(1,i)
        planco(2,i)=pobs(2,i)-pvu(2,i)
        planco(3,i)=pobs(3,i)-pvu(3,i)
        planco(4,i)=-1.e+10
        cutbd(i)=coupe+1   ! pas de coupe 
        modcut(i)=opaque_cut
      endif
      call savfen(0)  ! init des piles des valeurs sauvees 
      call afiche(-level)
      end
