      integer function ygtnam(ident,sizden,name,refnam,
     &siznam,nbname,nbcara,iadr)
       include 'td2d_params.ins'
c=============================================================
      integer sizden,refnam(mxname),siznam(mxname),nbname,nbcara
      integer iadr,j,k
      character ident*(*),name(mxcara)*1
c
c     en entree ident,sizden name,refnam,siznam,nbname,nbcara
c     en sortie  ygtnam=faux si on n'a pas trouve ident
c                ygtnam=vrais si on a trouve ident
c                  et iadr adresse dans refnam,siznam,.... de ident
c
c===================================================================
c     on recherche a partir des derniers declares
      do 1 iadr=nbname,1,-1
        if(sizden.ne.siznam(iadr))goto 1
        j=refnam(iadr)
        do 2 k=1,sizden
           if(name(j+k-1).ne.ident(k:k))goto 1
2       continue
c       on a trouve ident
        ygtnam=vrais
        return
1     continue
c     on n'a pas trouve ident
      ygtnam=faux
      end
