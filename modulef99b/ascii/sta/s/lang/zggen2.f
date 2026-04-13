      subroutine zggen2(cod,i,gener,sizgen,ptgen,codgen,typ,indir)
      integer cod,i,sizgen,gener(sizgen),ptgen,typ
      character*1 indir
      logical codgen
c     genere l'instruction  [cod] i
      include 'zgparam.ins'
      external zgcode,zgtype
      character*12 zgcode
      character*8  zgtype

      if(ptgen.ge.sizgen-2)then
        print*,'ERREUR:PLUS DE PLACE POUR CODE GENERE!...'
        ptgen=sizgen+1
        return
      endif
      ptgen=ptgen+1
      gener(ptgen)=cod +1000*abs(typ)
      if(indir.eq.'*')then
         gener(ptgen)=-gener(ptgen)
      endif
      ptgen=ptgen+1
      gener(ptgen)=i
      if(codgen)then
        print*,ptgen-1,' --> ',indir,'[',zgcode(gener(ptgen-1)),']  '
     +        ,zgtype(gener(ptgen-1)),'   ',i
      endif
      end
