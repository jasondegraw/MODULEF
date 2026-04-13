      subroutine ygconv(typ,gener,sizgen,ptgen,codgen,start,inproc)
      integer typ,sizgen,gener(sizgen),ptgen,start
      logical codgen,inproc
      include 'td2d_params.ins'
      include 'genere.ins'
      external valmotcle
      integer  valmotcle

c     gener une convertion dans le type TYP de la variable
      if(ptgen.ge.sizgen-3)then
        print*,'ERREUR YGCONV: PLUS DE PLACE POUR CODE GENERE!...'      #FR
c       print*,'ERROR YGCONV: NO MORE ROOM FOR GENERATED CODE!...'      #GB
        ptgen=sizgen+1
        return
      endif
      if(gener(1).eq.0.and. .not. inproc)then
         gener(1)=ptgen+1
         start=gener(1)
         print*,' ygconv:nouveau debut de execution=',gener(1)
      endif
      ptgen=ptgen+1
      gener(ptgen)=foncin +1000*abs(typ)
      ptgen=ptgen+1
      gener(ptgen)=1
      ptgen=ptgen+1
      if(codgen)then
        print*,ptgen-2,' --> ','[fonction_interne] '
        print*,ptgen-1,' --> ','nombre de parametres 1'
      endif
      if(abs(typ).eq.bool.or.abs(typ).eq.fbool)then
        gener(ptgen)=valmotcle('bool')
        if(codgen)print*,ptgen,' --> CONV en bool'
      elseif(abs(typ).eq.entier.or.abs(typ).eq.fentier)then
        gener(ptgen)=valmotcle('int')
        if(codgen)print*,ptgen,' --> CONV en entier'
      elseif(abs(typ).eq.reel.or.abs(typ).eq.freel)then
        gener(ptgen)=valmotcle('float')
        if(codgen)print*,ptgen,' --> CONV en reel'
      elseif(abs(typ).eq.dynamique.or.abs(typ).eq.fdynamique)then
        gener(ptgen)=valmotcle('float')
        if(codgen)print*,ptgen,' --> CONV en reel dynamique'
      elseif(abs(typ).eq.double.or.abs(typ).eq.fdouble)then
        gener(ptgen)=valmotcle('dble') 
        if(codgen)print*,ptgen,' --> CONV en double'
      elseif(abs(typ).eq.chaine.or.abs(typ).eq.fchaine)then
        gener(ptgen)=valmotcle('charac')
        if(codgen)print*,ptgen,' --> CONV en chaine'
      else
        print*,'ERREUR YGCONV TYPE INCONNU?',typ                        #FR
c       print*,'ERROR YGCONV UNKNOWN TYPE?',typ                         #GB
        ptgen=ptgen-3
      endif  
      end
