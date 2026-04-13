      integer function findid (id,tab,nbid,mxid)
      integer nbid,mxid,i
      character*(*) id,tab(mxid)
      if(id.ne.' ') then
        do 10 i=1,nbid
          if(id.eq.tab(i)) then
            findid = i
            return
          endif
10      continue
      endif
      nbid = nbid + 1
      if(nbid.gt.mxid) then
          print *,' erreur depassement de la pile des variables ',id
          nbid = mxid
      endif
      findid = -nbid
      tab(nbid) = id
      end
