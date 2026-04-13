      integer function lgfind (id,tab,nbid,mxid,ptout)
      integer nbid,mxid,i,ptout
      character*(*) id,tab(mxid)
      character*255 string

      if(id.ne.' ') then
        do 10 i=1,nbid
          if(id.eq.tab(i)) then
            lgfind = i
            return
          endif
10      continue
      endif
      nbid = nbid + 1
      if(nbid.gt.mxid) then
        write(string,'(a,i3)')
     +    ' erreur depassement de la pile des variables ',id
        call printy(string,ptout)
        nbid = mxid
      endif
      lgfind = -nbid
      tab(nbid) = id
      end

