# bnec() as the package defines it. A test that replaces bnec() to intercept
# the component fits of bnec(factorise = TRUE) calls this for the factorised
# call itself, which would otherwise reach the replacement.
bnec_unmocked <- bnec
