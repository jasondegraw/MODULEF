      subroutine ecrire_visu(dimc,stypcle,typob,name_in
     +                             ,skin,typ_out,name_out)
      character*1 dimc
      character*4  stypcle,typob
      character*(*) name_in,typ_out,name_out
      logical skin
      include 'td2d.ins'
      include 'bds.ins'
      external pticod
      integer  pticod
      external get_obj,find_obj
      integer  get_obj,find_obj
c ======================================================================
      character*255 nomobj
      integer dimm,typag
      integer l_in,l_typ,l_out
      integer pto
      logical bin
         
      read(dimc,'(i1)')dimm
      if(stypcle.eq.'topo')then
        typag=topologie
      else
        print*,' ERREUR ECRIRE_VISU On ne peut ecrire que des topologie'#FR
c       print*,' ERROR ECRIRE_VISU We only write topology'              #GB
        print*,'      ',stypcle
        return
      endif
      l_in  = len(name_in)
      l_out = len(name_out)
      l_typ = len(typ_out)
      nomobj=name_in(1:l_in)

      print*,'ECRIRE_VISU "',dimc//','//stypcle//','//typob//','
     +      //nomobj(1:l_in)
     +      ,'" skin',skin
     +      ,' SUR "',typ_out,'"   "',name_out,'"'

      pto=find_obj(nomobj(1:L_IN),typob,typag,dimm)
      if(pto.gt.0)then
        print*,'ECRIRE_VISU:'
        print*,'    L''objet "'//nomobj(1:l_in)//'" est  present.'      #FR
c       print*,'    Object "'//nomobj(1:l_in)//'" is  present.'         #GB
        print*,'      Avec comme type: "'//typob//'"'                   #FR
c       print*,'      With type: "'//typob//'"'                         #GB
      else
        print*,'ERREUR ECRIRE_VISU:'
        print*,'  L''objet "'//nomobj(1:l_in)//'" N''existe pas!.'      #FR
c       print*,'  Object "'//nomobj(1:l_in)//'" Does not existe!.'      #GB
        return
      endif

      if(    typ_out.eq.'nopo')then
        call ecr_nopo(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m,xm)
      elseif(typ_out.eq.'am_fmt')then
        bin=.false.
        call ecr_am_fmt(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m,bin)
      elseif(typ_out.eq.'amdba3')then
        call ecr_amdba3(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m)
      elseif(typ_out.eq.'amdba')then
        call ecr_amdba(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m)
      elseif(typ_out.eq.'am')then
        bin=.true.
        call ecr_am_fmt(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m,bin)
      elseif(typ_out.eq.'mesh')then
        call ecr_mesh(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m)
      elseif(typ_out.eq.'msh2')then
        call ecr_msh2(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto)),m(adflg(pto))
     +       ,name_out,skin,m)
      elseif(typ_out.eq.'mshb')then
        bin=.true.
        call ecr_msh3(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m,bin)
      elseif(typ_out.eq.'msh3')then
        bin=.false.
        call ecr_msh3(typob,dimobj(pto),nbsobj(pto),nbeobj(pto)
     +       ,xm(adcoor(pto)),m(adsom(pto)),m(adtyp(pto)),m(advoi(pto))
     +       ,m(adrefe(pto)),m(adrefs(pto)),m(adreff(pto))
     +       ,name_out,skin,m,bin)
      endif 
      end

