# What Mes's configure writes, for the copy in $PWD.
set -e
printf '#define MES_VERSION "0.24.2"\n#undef SYSTEM_LIBC\n' > include/mes/config.h
mkdir include/arch
cp include/linux/x86_64/kernel-stat.h include/linux/x86_64/syscall.h include/arch/
