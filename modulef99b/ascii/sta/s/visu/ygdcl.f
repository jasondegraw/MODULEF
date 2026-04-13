      subroutine ygdcl(ident,sizden,typden,typnam,name,refnam,
     & siznam,nbname,nbcara,iadr,valid,adrgen)
       include 'td2d_params.ins'
c===================================================================
      integer sizden,refnam(mxname),siznam(mxname),nbname,nbcara
      integer typden,typnam(mxname),valid(mxname),iadr,k
      integer adrgen(mxname)
      character ident*(*),name(mxcara)*1
c
c     en entree ident,sizden name,refnam,siznam,nbname,nbcara
c     en sortie  name,refnam,siznam,nbname,nbcara
c                iadr adresse dans refnam,siznam,.... de ident
c
c===================================================================
      nbname=nbname+1
      if(nbname.gt.mxname)then
        print*,'######erreur ygdcl, plus de place: augmenter mxname=',
     &            mxname
        return
      endif
      if(nbcara+sizden.gt.mxcara)then
        print*,'######erreur ygdcl, plus de place: augmenter mxcara='
     &         ,mxcara
        return
      endif
      iadr=nbname
c     on ecrit le nom a la fin de name
      refnam(iadr)=nbcara
      typnam(iadr)=typden
      do  k=1,sizden
        name(nbcara+k-1)=ident(k:k)
      enddo
      nbcara=nbcara+sizden
      siznam(iadr)=sizden
      valid(iadr)=vide
      adrgen(iadr)=vide
c      print*,'ygdcl "',ident(1:sizden),'"   typ=',typnam(iadr)
      end
