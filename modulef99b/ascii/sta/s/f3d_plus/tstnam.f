      logical function tstnam(nom)
      include 'data_f3d.ins'
      integer nom
      integer i
      real bidon(3)
c
      tstnam=.true.
      nom6c(1)=nom
      call perfgn(18,bidon,bidon,bidon,0,i,0,nom6c,' ')
      if(i.ne.0)tstnam=.false.
      end
