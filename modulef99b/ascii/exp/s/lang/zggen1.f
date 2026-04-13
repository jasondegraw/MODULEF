      subroutine zggen1(cod,gener,sizgen,ptgen,codgen,typ,indir)
      integer cod,sizgen,gener(sizgen),ptgen,typ
      character*1 indir
      logical codgen
c     genere l'instruction  [cod]
      include 'zgparam.ins'
      external zgcode,zgtype
      character*12 zgcode
      character*8  zgtype

      if(ptgen.ge.sizgen-1)then
        print*,'ERREUR:PLUS DE PLACE POUR CODE GENERE!...'
        ptgen=sizgen+1
        return
      endif
      ptgen=ptgen+1
      gener(ptgen)=cod +1000*abs(typ)
      if(indir.eq.'*')then
         gener(ptgen)=-gener(ptgen)
      endif
      if(codgen)then
        print*,ptgen,' --> ',indir,'[',zgcode(gener(ptgen)),']  '
     +       ,zgtype(gener(ptgen))
      endif
      end
