      subroutine resfen(n)
      integer n     
c     restaure la fenetre marquee depuis les piles circulaires 
c     si n=1  suivante
c     si n=-1 precedente
       include 'td2d.ins'
c ======================================================================
      integer i,k
        
      if(fmark.le.0)then
        call instxt(outfil,'ERREUR:RESFEN: pas de fenetre marquee')     #FR
c       call instxt(outfil,'ERROR:RESFEN: no marked window')            #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(n.gt.0)then
        nuvue(fmark)=mod(nuvue(fmark)+1,nbfsav)  ! suivante 
      elseif(n.lt.0)then
        nuvue(fmark)=mod(nuvue(fmark)+nbfsav-1,nbfsav) ! precedent 
      endif
c      print*,'RESFEN : NUVUE=',NUVUE(FMARK)
      do i=1,3
        pobs(i,fmark)=savobs(i,nuvue(fmark),fmark)
        pvu(i,fmark)=savpvu(i,nuvue(fmark),fmark)
      enddo
      dimfen(fmark)=savdim(nuvue(fmark),fmark)
      alpha(fmark)=savalf(nuvue(fmark),fmark)
      verti(fmark)=savert(nuvue(fmark),fmark)
      do i=1,6
        masque(i,fmark)=savmsq(i,nuvue(fmark),fmark)
      enddo
      surnd(fmark)=savsrn(nuvue(fmark),fmark)
      shrink(fmark)=savshr(nuvue(fmark),fmark)
      vshrnk(fmark)=savvsh(nuvue(fmark),fmark)
      qvoir(fmark)=savqvr(nuvue(fmark),fmark)
      coplan(fmark)=savcop(nuvue(fmark),fmark)
      drwtra(fmark)=savdra(nuvue(fmark),fmark)
      colfac(fmark)=savcof(nuvue(fmark),fmark)
      coltrt(fmark)=savcot(nuvue(fmark),fmark)
      do i=1,3
        itrsdb(i,fmark)=savitr(i,nuvue(fmark),fmark)
      enddo
      typtra(fmark)=savtyp(nuvue(fmark),fmark)
      do k=1,2
        numtra(k,fmark)=savnum(k,nuvue(fmark),fmark)
      enddo
      drwiso(fmark)=savdri(nuvue(fmark),fmark)
      nbiso(fmark)=savnbi(nuvue(fmark),fmark)
      vmiso(fmark)=savvmi(nuvue(fmark),fmark)
      vmaso(fmark)=savvma(nuvue(fmark),fmark)
      filiso(fmark)=savfil(nuvue(fmark),fmark)
      sviso(fmark)=savsvi(nuvue(fmark),fmark)
      cutbd(fmark)=savcut(nuvue(fmark),fmark)
      do k=1,4
        planco(k,fmark)=savpla(k,nuvue(fmark),fmark)
      enddo
      modcut(fmark)=savmod(nuvue(fmark),fmark)
      nbbase(fmark)=savnbb(nuvue(fmark),fmark)
      do k=1,maxbas
        valbas(k,fmark)=savval(k,nuvue(fmark),fmark)
        do i=1,3
          colbas(i,k,fmark)=savcob(i,k,nuvue(fmark),fmark)
        enddo
        do i=1,2
          ncobas(i,k,fmark)=savnco(i,k,nuvue(fmark),fmark)
        enddo
        denbas(k,fmark)=savden(k,nuvue(fmark),fmark)
        raibas(k,fmark)=savrai(k,nuvue(fmark),fmark)
      enddo
      nbvals(fmark)=savnbv(nuvue(fmark),fmark)
      rvbiso(fmark)=savrvb(nuvue(fmark),fmark)
      do k=1,maxiso+maxbas
        tciso(k,fmark)=savtci(k,nuvue(fmark),fmark)
        tviso(k,fmark)=savtvi(k,nuvue(fmark),fmark)
      enddo
      nbciso(fmark)=savnbc(nuvue(fmark),fmark)
      etafen(fmark)=saveta(nuvue(fmark),fmark)
      end
