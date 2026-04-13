      subroutine yggen2(cod,i,gener,sizgen,ptgen,codgen,typ,indir
     +                 ,start,inproc)
      integer cod,i,sizgen,gener(sizgen),ptgen,typ,start
      character*1 indir
      logical codgen,inproc
c     genere l'instruction  [cod] i
      include 'td2d_params.ins'
      include 'genere.ins'
      external ygcode,ygtype
      character*12 ygcode
      character*12  ygtype

      if(ptgen.ge.sizgen-2)then
        print*,'ERREUR:PLUS DE PLACE POUR CODE GENERE!...'
        ptgen=sizgen+1
        return
      endif
      if(gener(1).eq.0.and. .not. inproc)then
         gener(1)=ptgen+1
         start=gener(1)
         print*,' yggen2:nouveau debut de execution=',gener(1)
        print*,gener(1),' --> ',indir,'[',ygcode(cod +1000*abs(typ)),']'
      endif
      ptgen=ptgen+1
      gener(ptgen)=cod +1000*abs(typ)
      if(indir.eq.'*')then
         gener(ptgen)=-gener(ptgen)
      endif
      ptgen=ptgen+1
      gener(ptgen)=i
      if(codgen)then
        print*,ptgen-1,' --> ',indir,'[',ygcode(gener(ptgen-1)),']  '
     +        ,ygtype(gener(ptgen-1)),'   ',i
      endif
      end   
