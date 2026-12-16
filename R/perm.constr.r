perm.constr<-function(A,perm,igf)
{
A@x<-as.double(igf)  # x slot must be double (Matrix >= 1.6)
A<-A[perm,perm]
ind<-unique(A@x)
n<-length(ind)
z<-rep(0,n)
z[ind]<-1:n
igf<-z[A@x]
igf
}


