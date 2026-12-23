FROM docker.io/library/alpine:3.24
RUN apk add --no-cache gcc make musl-dev linux-headers curl
RUN curl -fsSL https://github.com/cisco/ChezScheme/releases/download/v10.4.1/csv10.4.1.tar.gz -o /tmp/chez.tar.gz \
 && mkdir /chez && tar -xzf /tmp/chez.tar.gz -C /chez --strip-components=1 && rm /tmp/chez.tar.gz \
 && cd /chez && ./configure -m=ta6le --threads --disable-x11 --disable-curses && make -j4 && make install
