      subroutine ygpshc(x,typ,gener,sizgen,ptgen,rmem,mem,dmem,sizmem
     +    ,adrval,codgen,init,start,inproc)
c     trouve un emplacement memoire pour la constante x
      double precision x
      integer sizgen,sizmem,typ,gener(sizgen),ptgen,mem(sizmem)
      integer adrval,init,start
      real rmem(sizmem)
      double precision dmem(sizmem/2)
      logical codgen,inproc
c      
      include 'td2d_params.ins'
      include 'genere.ins'
      integer i,adr
      integer mxcts
      parameter(mxcts=1024)
      integer typcts(mxcts)
      integer adcts(mxcts)
      integer icts(mxcts)
      real rcts(mxcts)
      double precision dcts(mxcts)
      integer ptcts

      save ptcts,adcts,typcts,icts,rcts,dcts
       
      if(init.eq.vrais)then
        ptcts=0
        return
      endif
c     recherche si la constante existe deja
      if(ptcts.gt.mxcts)then
        print*,'WARNING YGPSHC TROP DE CONSTANTES'
        ptcts=mxcts
      endif
      do i=1,ptcts
        if(abs(typ).eq.entier)then
          if(typcts(i).eq.entier.and.icts(i).eq.x)then
            adr=adcts(i)
            goto 1
          endif
        elseif(abs(typ).eq.bool)then
          if(typcts(i).eq.bool.and.icts(i).eq.x)then
            adr=adcts(i)
            goto 1
          endif
        elseif(abs(typ).eq.reel)then
          if(typcts(i).eq.reel.and.rcts(i).eq.x)then
            adr=adcts(i)
            goto 1
          endif
        elseif(abs(typ).eq.dynamique)then
          if(typcts(i).eq.dynamique.and.rcts(i).eq.x)then
            adr=adcts(i)
            goto 1
          endif
        elseif(abs(typ).eq.double)then
          if(typcts(i).eq.double.and.dcts(i).eq.x)then
            adr=adcts(i)
            goto 1
          endif
        elseif(abs(typ).eq.chaine)then
c         cas non traite
c          print*,' YGPSHC      cas non traite CHAINE'
          return
        else
          print*,'ERREUR:YGPSHC TYP INCONNU',typ
          print*,'ptcts=',ptcts
          print*,'x=',x
        endif
      enddo
      ptcts=ptcts+1
      adrval=adrval+1
      if(adrval.ge.sizmem-1)then
        print*,'ERREUR:PLUS DE PLACE MEMOIRE!....'
        adrval=sizmem+1
        return
      endif
      if(ptcts.gt.mxcts)then
        print*,'WARNING:PLUS DE PLACE POUR GESTION DES CONSTANTES'
      endif
      if(abs(typ).eq.entier.or.abs(typ).eq.bool)then
        mem(adrval)=x
        if(ptcts.le.mxcts)icts(ptcts)=x
      elseif(abs(typ).eq.reel)then
        rmem(adrval)=x
        if(ptcts.le.mxcts)rcts(ptcts)=x
      elseif(abs(typ).eq.double)then
        if(mod(adrval,2).eq.0)then
          adrval=adrval+1 
        endif
        dmem(adrval/2+1)=x
        if(ptcts.le.mxcts)dcts(ptcts)=x
      elseif(abs(typ).eq.chaine)then
c       cas non traite
          print*,' YGPSHC      cas non traite CHAINE'
        return
      endif
      if(ptcts.le.mxcts)then
        adcts(ptcts)=adrval
        typcts(ptcts)=abs(typ)
      endif
      adr=adrval
      if(abs(typ).eq.double)then
        adrval=adrval+1   ! car double 
      endif
1     continue

      call yggen2(pushid,adr,gener,sizgen,ptgen,codgen,typ,' '
     +           ,start,inproc)
      if(codgen)then
        if(abs(typ).eq.entier.or.abs(typ).eq.bool)then
          print*,'       valeur=',mem(adr),' ix=',x
        elseif(abs(typ).eq.reel)then
          print*,'       valeur=',rmem(adr),' rx=',x
        elseif(abs(typ).eq.double)then
          print*,'       valeur=',dmem(adr/2+1),' dx=',x
        elseif(abs(typ).eq.chaine)then
          print*,' YGPSHC      cas non traite CHAINE'
        endif
        print*,'         adresse=',adr
      endif   
      end

