      subroutine zgconv(typ,gener,sizgen,ptgen,codgen)
      integer typ,sizgen,gener(sizgen),ptgen
      logical codgen
      include 'zgparam.ins'

c     gener une convertion dans le type de la variable
      if(ptgen.ge.sizgen-3)then
        print*,'ERREUR:PLUS DE PLACE POUR CODE GENERE!...'
        ptgen=sizgen+1
        return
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
        gener(ptgen)=521
        if(codgen)print*,ptgen,' --> CONV en bool'
      elseif(abs(typ).eq.entier.or.abs(typ).eq.fentier)then
        gener(ptgen)=513
        if(codgen)print*,ptgen,' --> CONV en entier'
      elseif(abs(typ).eq.reel.or.abs(typ).eq.freel)then
        gener(ptgen)=517
        if(codgen)print*,ptgen,' --> CONV en reel'
      elseif(abs(typ).eq.double.or.abs(typ).eq.fdouble)then
        gener(ptgen)=518 
        if(codgen)print*,ptgen,' --> CONV en double'
      elseif(abs(typ).eq.chaine.or.abs(typ).eq.fchaine)then
        gener(ptgen)=522 
        if(codgen)print*,ptgen,' --> CONV en chaine'
      else
        print*,'ERREUR ZGCONV TYPE INCONNU?',typ
      endif  
      end
