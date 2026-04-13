      subroutine savfen(n)
      integer n  
c     sauve la fenetre marquee dans des piles circulaires 
c     si n=0 on initialise toute la pile
       include 'td2d.ins'
c ======================================================================
      integer i,j,k
       
      if(fmark.le.0)then
        call instxt(outfil,'ERREUR:SAVFEN: pas de fenetre marquee')      #FR
c       call instxt(outfil,'ERROR:SAVFEN: no marked window')             #GB
        call afftxt(outfil)
        call dring
        return
      endif
      if(n.eq.0)then   ! on initialise toutes les valeurs 
        nuvue(fmark)=0
        do j=0,nbfsav-1
          do k=1,3
            savobs(k,j,fmark)=pobs(k,fmark)
            savpvu(k,j,fmark)=pvu(k,fmark)
          enddo
          savdim(j,fmark)=dimfen(fmark)
          savalf(j,fmark)=alpha(fmark)
          savert(j,fmark)=verti(fmark)
          do k=1,6
            savmsq(k,j,fmark)=masque(k,fmark)
          enddo
          savsrn(j,fmark)=surnd(fmark)
          savshr(j,fmark)=shrink(fmark)
          savvsh(j,fmark)=vshrnk(fmark)
          savqvr(j,fmark)=qvoir(fmark)
          savcop(j,fmark)=coplan(fmark)
          savdra(j,fmark)=drwtra(fmark)
          savcof(j,fmark)=colfac(fmark)
          savcot(j,fmark)=coltrt(fmark)
          do k=1,3
            savitr(k,j,fmark)=itrsdb(k,fmark)
          enddo
          savtyp(j,fmark)=typtra(fmark)
          do k=1,2
            savnum(k,j,fmark)=numtra(k,fmark)
          enddo
          savdri(j,fmark)=drwiso(fmark)
          savnbi(j,fmark)=nbiso(fmark)
          savvmi(j,fmark)=vmiso(fmark)
          savvma(j,fmark)=vmaso(fmark)
          savfil(j,fmark)=filiso(fmark)
          savsvi(j,fmark)=sviso(fmark)
          savcut(j,fmark)=cutbd(fmark)
          do k=1,4
            savpla(k,j,fmark)=planco(k,fmark)
          enddo
          savmod(j,fmark)=modcut(fmark)
          savnbb(j,fmark)=nbbase(fmark)
          do k=1,maxbas
            savval(k,j,fmark)=valbas(k,fmark)
            do i=1,3
              savcob(i,k,j,fmark)=colbas(i,k,fmark)
            enddo
            do i=1,2
              savnco(i,k,j,fmark)=ncobas(i,k,fmark)
            enddo
            savden(k,j,fmark)=denbas(k,fmark)
            savrai(k,j,fmark)=raibas(k,fmark)
          enddo
          savnbv(j,fmark)=nbvals(fmark)
          savrvb(j,fmark)=rvbiso(fmark)
          do k=1,maxiso+maxbas
            savtci(k,j,fmark)=tciso(k,fmark)
            savtvi(k,j,fmark)=tviso(k,fmark)
          enddo
          savnbc(j,fmark)=nbciso (fmark)
          saveta(j,fmark)=etafen(fmark)
        enddo
      else
c       on incremente et on sauve
        nuvue(fmark)=mod(nuvue(fmark)+1,nbfsav)
c        print*,'SAVFEN  NUVUE=',NUVUE(FMARK)
        do k=1,3
          savobs(k,nuvue(fmark),fmark)=pobs(k,fmark)
          savpvu(k,nuvue(fmark),fmark)=pvu(k,fmark)
        enddo
        savalf(nuvue(fmark),fmark)=alpha(fmark)
        savert(nuvue(fmark),fmark)=verti(fmark)
        do k=1,6
          savmsq(k,nuvue(fmark),fmark)=masque(k,fmark)
        enddo
        savshr(nuvue(fmark),fmark)=shrink(fmark)
        savqvr(nuvue(fmark),fmark)=qvoir(fmark)
        savcop(nuvue(fmark),fmark)=coplan(fmark)
        savdra(nuvue(fmark),fmark)=drwtra(fmark)
        savcof(nuvue(fmark),fmark)=colfac(fmark)
        savcot(nuvue(fmark),fmark)=coltrt(fmark)
        do k=1,3
          savitr(k,nuvue(fmark),fmark)=itrsdb(k,fmark)
        enddo
        savtyp(nuvue(fmark),fmark)=typtra(fmark)
        do k=1,2
          savnum(k,nuvue(fmark),fmark)=numtra(k,fmark)
        enddo
        savdri(nuvue(fmark),fmark)=drwiso(fmark)
        savnbi(nuvue(fmark),fmark)=nbiso(fmark)
        savvmi(nuvue(fmark),fmark)=vmiso(fmark)
        savvma(nuvue(fmark),fmark)=vmaso(fmark)
        savfil(nuvue(fmark),fmark)=filiso(fmark)
        savsvi(nuvue(fmark),fmark)=sviso(fmark)
        savcut(nuvue(fmark),fmark)=cutbd(fmark)
        do k=1,4
          savpla(k,nuvue(fmark),fmark)=planco(k,fmark)
        enddo
        savmod(nuvue(fmark),fmark)=modcut(fmark)
        savnbb(nuvue(fmark),fmark)=nbbase(fmark)
        do k=1,maxbas
          savval(k,nuvue(fmark),fmark)=valbas(k,fmark)
          do i=1,3
            savcob(i,k,nuvue(fmark),fmark)=colbas(i,k,fmark)
          enddo
          do i=1,2
            savnco(i,k,nuvue(fmark),fmark)=ncobas(i,k,fmark)
          enddo
          savden(k,nuvue(fmark),fmark)=denbas(k,fmark)
          savrai(k,nuvue(fmark),fmark)=raibas(k,fmark)
        enddo
        savnbv(nuvue(fmark),fmark)=nbvals(fmark)
        savrvb(nuvue(fmark),fmark)=rvbiso(fmark)
        do k=1,maxiso+maxbas
          savtci(k,nuvue(fmark),fmark)=tciso(k,fmark)
          savtvi(k,nuvue(fmark),fmark)=tviso(k,fmark)
        enddo
        savnbc(nuvue(fmark),fmark)=nbciso (fmark)
        saveta(nuvue(fmark),fmark)=etafen(fmark)
      endif
      end
