      subroutine zggen3(cod,i1,i2,gener,sizgen,ptgen,codgen,typ,indir)
      integer cod,i1,i2,sizgen,gener(sizgen),ptgen,typ
      character*1 indir
      logical codgen
c     genere l'instruction  [cod] i1 i2
      include 'zgparam.ins'
      external zgcode,zgtype
      character*12 zgcode
      character*8  zgtype

      if(ptgen.ge.sizgen-3)then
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
      gener(ptgen)=i1
      ptgen=ptgen+1
      gener(ptgen)=i2
      if(codgen)then
        print*,ptgen-2,' --> ',indir,'[',zgcode(gener(ptgen-2)),']  '
     +       ,zgtype(gener(ptgen-2)),'   ',i1,i2
      endif
      end
