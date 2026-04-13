      integer function zgtnam(ident,sizden,name,refnam,
     &siznam,nbname,nbcara,iadr)

       include 'zgparam.ins'

      integer sizden,refnam(mxname),siznam(mxname),nbname,nbcara
      integer iadr,j,k
      character ident*(*),name(mxcara)*1
c
c     en entree ident,sizden name,refnam,siznam,nbname,nbcara
c     en sortie  zgtnam=faux si on n'a pas trouve ident
c                zgtnam=vrais si on a trouve ident
c                  et iadr adresse dans refnam,siznam,.... de ident
c
c     on recherche a partir des derniers declares
      do 1 iadr=nbname,1,-1
        if(sizden.ne.siznam(iadr))goto 1
        j=refnam(iadr)
        do 2 k=1,sizden
           if(name(j+k-1).ne.ident(k:k))goto 1
2       continue
c       on a trouve ident
        zgtnam=vrais
        return
1     continue
c     on n'a pas trouve ident
      zgtnam=faux
      end
