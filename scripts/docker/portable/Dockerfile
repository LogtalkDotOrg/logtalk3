#############################################################################
## 
##   Logtalk Dockerfile
##   Last updated on December 11, 2026
## 
##   This file is part of Logtalk <https://logtalk.org/>  
##   SPDX-FileCopyrightText: 2017-2026 Paulo Moura <pmoura@logtalk.org>
##   SPDX-License-Identifier: Apache-2.0
##   
##   Licensed under the Apache License, Version 2.0 (the "License");
##   you may not use this file except in compliance with the License.
##   You may obtain a copy of the License at
##   
##       http://www.apache.org/licenses/LICENSE-2.0
##   
##   Unless required by applicable law or agreed to in writing, software
##   distributed under the License is distributed on an "AS IS" BASIS,
##   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
##   See the License for the specific language governing permissions and
##   limitations under the License.
## 
#############################################################################


FROM ubuntu:jammy

LABEL org.opencontainers.image.authors="pmoura@logtalk.org"

VOLUME ["/source"]

# Arguments

# Logtalk
ARG LOGTALK_VERSION=master
ARG LOGTALK_TEXINFO_VERSION=3.105.0
# Backends
ARG B_VERSION=81
ARG CIAO_VERSION=v1.26.0
ARG CX_VERSION=0.98.3
ARG ECLIPSE_VERSION=7.2_13
ARG GNU_VERSION=master
ARG SHUMWAY_VERSION=main
ARG SWI_VERSION=master
ARG TAU_VERSION=0.3.4
ARG TREALLA_VERSION=main
ARG XSB_VERSION=git-origin
ARG YAP_VERSION=master

# Logtalk environment
ENV LOGTALKHOME=/usr/local/share/logtalk
ENV LOGTALKUSER=/root/logtalk

WORKDIR /downloads

# Install Logtalk library and developer tool dependencies
RUN apt-get update \
    && apt-get install --no-install-recommends -y \
        curl \
        wget \
        direnv \
        fop \
        git \
        gnupg2 \
        graphviz \
        lynx \
        w3m \
        links2 \
        info \
        libarchive-tools \
        python3-pip \
        software-properties-common \
        texinfo \
        texlive-latex-extra \
        tex-gyre \
        latexmk \
        xsltproc \
        gh \
        openssl \
        socat \
        coinor-cbc \
        coinor-libcbc-dev \
        glpk-utils \
        libglpk-dev \
        libmpfr-dev \
    && rm -rf /var/lib/apt/lists/* \
    && python3 -m pip install pygments==2.20.0 \
    && python3 -m pip install sphinx==7.4.7 \
    && python3 -m pip install sphinx_rtd_theme==2.0.0 \
    && python3 -m pip install sphinxcontrib-spelling==8.0.1 \
    && python3 -m pip install clingo \
    && python3 -m pip install problog \
    && python3 -m pip install python-sat \
    && python3 -m pip install z3-solver

# Install a recent ncat (7.99) from source – Ubuntu 22.04 only has an old version
RUN apt-get update \
    && apt-get install --no-install-recommends -y \
        build-essential \
        libssl-dev \
        libpcap-dev \
        liblua5.3-dev \
        bison \
        flex \
    && cd /tmp \
    && curl -fsSL https://nmap.org/dist/nmap-7.99.tar.bz2 -o nmap-7.99.tar.bz2 \
    && tar xjf nmap-7.99.tar.bz2 \
    && cd nmap-7.99 \
    && ./configure \
        --prefix=/usr/local \
        --without-zenmap \
        --without-ndiff \
        --without-nping \
        --without-nmap-update \
    && make -j$(nproc) build-ncat \
    && make install-ncat \
    && cd / \
    && rm -rf /tmp/nmap-7.99* \
    && apt-get purge -y bison flex \
    && apt-get autoremove -y \
    && rm -rf /var/lib/apt/lists/*

# Install Bitwuzla - commented out as it requires GLIBC 2.8
# WORKDIR /downloads
# RUN curl -OL https://github.com/bitwuzla/bitwuzla/releases/download/0.11.1/Bitwuzla-Linux-x86_64-static.zip \
#     && unzip Bitwuzla-Linux-x86_64-static.zip \
#     && rm Bitwuzla-Linux-x86_64-static.zip
# ENV PATH=$PATH:/downloads/Bitwuzla-Linux-x86_64-static/bin

# Install cadical
WORKDIR /downloads
RUN curl -sL https://github.com/arminbiere/cadical/archive/refs/tags/rel-3.1.0.tar.gz | tar xz \
    && cd cadical-rel-3.1.0/src \
    && ./configure && make && mv ../build/cadical /usr/local/bin \
    && rm -rf /downloads/cadical-rel-3.1.0

# Install cvc5
WORKDIR /downloads
RUN curl -OL https://github.com/cvc5/cvc5/releases/download/cvc5-1.4.2/cvc5-Linux-x86_64-static-gpl.zip \
    && unzip cvc5-Linux-x86_64-static-gpl.zip -d .
ENV PATH=$PATH:/downloads/cvc5-Linux-x86_64-static-gpl/bin

# Install Kissat
WORKDIR /downloads
RUN curl -sL https://github.com/arminbiere/kissat/archive/refs/tags/rel-4.0.4.tar.gz | tar xz \
    && cd kissat-rel-4.0.4/src \
    && ./configure && make && mv ../build/kissat /usr/local/bin \
    && rm -rf /downloads/kissat-rel-4.0.4

# Install Ganak
WORKDIR /downloads
RUN curl -sL https://github.com/meelgroup/ganak/releases/download/release%2Fv2.10.1/ganak-v2.10.1-linux-amd64.tar.gz | tar xz \
    && mv bdnnf /usr/local/bin \
    && mv ganak /usr/local/bin \
    && mv ganak-model /usr/local/bin

# Install Open-WBO
WORKDIR /downloads
RUN git clone --depth 1 https://github.com/sat-group/open-wbo.git \
    && cd open-wbo \
    && make rs \
    && mv open-wbo_static /usr/local/bin/open-wbo \
    && rm -rf /downloads/open-wbo

# Install OptiMathSAT
WORKDIR /downloads
RUN curl -sL https://optimathsat.disi.unitn.it/releases/optimathsat-1.7.3/optimathsat-1.7.3-linux-64-bit.tar.gz | tar xz \
    && mv optimathsat-1.7.3-linux-64-bit/bin/optimathsat /usr/local/bin \
    && rm -rf /downloads/optimathsat-1.7.3-linux-64-bit

# Install yices2
RUN add-apt-repository ppa:sri-csl/formal-methods \
    && apt-get update \
    && apt-get install --no-install-recommends -y yices2

# Install MiniZinc
COPY --from=ghcr.io/minizinc/minizinc:2.10.1-dist /opt/minizinc /opt/minizinc
ENV PATH=/opt/minizinc/bin:$PATH LD_LIBRARY_PATH=/opt/minizinc/lib

# Intall SCIP Optimizatiuon Suite
RUN apt-get update \
    && apt-get install --no-install-recommends -y \
        libboost-program-options1.74.0 \
        libboost-serialization1.74.0 \
        libopenblas0 \
        libopenmpi3 \
        libtbb12 \
        libjansson4 \
    && curl -OL https://www.scipopt.org/download/release/scipoptsuite_10.1.0-1+jammy_amd64.deb \
    && dpkg -i scipoptsuite_10.1.0-1+jammy_amd64.deb \
    && rm -f scipoptsuite_10.1.0-1+jammy_amd64.deb

# Install HiGHS
WORKDIR /downloads
RUN curl --fail --location --remote-name https://github.com/ERGO-Code/HiGHS/releases/download/v1.16.1/highs-1.16.1-x86_64-linux-gnu-static-apache.tar.gz \
    && mkdir -p highs-1.16.1-x86_64-linux-gnu-static-apache \
    && tar --extract --gzip --file highs-1.16.1-x86_64-linux-gnu-static-apache.tar.gz --directory ./highs-1.16.1-x86_64-linux-gnu-static-apache
ENV PATH=$PATH:/downloads/highs-1.16.1-x86_64-linux-gnu-static-apache/bin

# Install Redis
RUN curl -fsSL https://packages.redis.io/gpg | gpg --dearmor -o /usr/share/keyrings/redis-archive-keyring.gpg \
    && chmod 644 /usr/share/keyrings/redis-archive-keyring.gpg \
    && echo "deb [signed-by=/usr/share/keyrings/redis-archive-keyring.gpg] https://packages.redis.io/deb $(lsb_release -cs) main" | tee /etc/apt/sources.list.d/redis.list \
    && apt-get update \
    && apt-get install --no-install-recommends -y redis

# Install Souffle
RUN wget https://souffle-lang.github.io/ppa/souffle-key.public -O /usr/share/keyrings/souffle-archive-keyring.gpg \
    && echo "deb [signed-by=/usr/share/keyrings/souffle-archive-keyring.gpg] https://souffle-lang.github.io/ppa/ubuntu/ stable main" | tee /etc/apt/sources.list.d/souffle.list \
    && apt-get update \
    && apt-get install --no-install-recommends -y souffle

# Install Vampire
RUN curl -OL https://github.com/vprover/vampire/releases/download/v5.1.2/vampire-Linux-X64.zip \
    && unzip vampire-Linux-X64.zip -d . \
    && mv vampire /usr/local/bin \
    && rm vampire-Linux-X64.zip

# Install glab
RUN curl -OL https://gitlab.com/gitlab-org/cli/-/releases/v1.130.0/downloads/glab_1.130.0_linux_amd64.deb \
    && dpkg -i glab_1.130.0_linux_amd64.deb \
    && rm -f glab_1.130.0_linux_amd64.deb

# Install Allure
RUN curl -OL https://github.com/allure-framework/allure2/releases/download/2.46.2/allure_2.46.2-1_all.deb \
    && dpkg -i allure_2.46.2-1_all.deb \
    && rm -f allure_2.46.2-1_all.deb

# Install Jupyter and the Logtalk kernel
RUN python3 -m pip install --upgrade jupyter_core \
    && python3 -m pip install --upgrade jupyterlab \
    && python3 -m pip install --upgrade notebook \
    && python3 -m pip install --upgrade jupytext \
    && python3 -m pip install --upgrade logtalk-jupyter-kernel \
    && python3 -m logtalk_kernel.install \
    && mkdir -p /root/.jupyter \
    && cd /root/.jupyter \
    && curl -O https://raw.githubusercontent.com/LogtalkDotOrg/logtalk-jupyter-kernel/master/logtalk_kernel/logtalk_kernel_config.py

# Install backend dependencies
RUN rm -rf /var/lib/apt/lists/* \
    && apt-get update \
    && DEBIAN_FRONTEND=noninteractive apt-get --no-install-recommends -y install tzdata \
    && apt-get install --no-install-recommends -y \
        build-essential \
        cmake \
        default-jdk \
        junit4 \
        libarchive-dev \
        libdb-dev \
        libedit-dev \
        libffi-dev \
        libgmp-dev \
        libgoogle-perftools-dev \
        libice-dev \
        libjpeg-dev \
        libossp-uuid-dev \
        libpcre2-dev \
        libreadline-dev \
        libssl-dev \
        libutf8proc-dev \
        libxext-dev \
        libxft-dev \
        libxinerama-dev \
        libxpm-dev \
        libxt-dev \
        libyaml-dev \
        memcached \
        nano \
        ncurses-dev \
        ninja-build \
        pandoc \
        pkg-config \
        rlwrap \
        tcl \
        tk \
        unixodbc-dev \
        xxd \
        zlib1g-dev \
    && rm -rf /var/lib/apt/lists/*

# Install SharpSAT-TD
WORKDIR /downloads
RUN git clone --depth 1 https://github.com/Laakeri/sharpsat-td.git \
    && cd sharpsat-td \
    && ./setupdev.sh static
ENV PATH=$PATH:/downloads/sharpsat-td/bin

# Install DotNet for Shumway Prolog
RUN add-apt-repository ppa:dotnet/backports \
    && apt-get update \
    && apt-get install --no-install-recommends -y dotnet-sdk-10.0

# Install Logtalk
RUN curl -sL https://github.com/LogtalkDotOrg/logtalk3/archive/${LOGTALK_VERSION}.tar.gz | tar xz \
    && logtalk3-${LOGTALK_VERSION}/scripts/install.sh -p /usr/local \
    && rm -rf logtalk3-${LOGTALK_VERSION} \
    && logtalk_user_setup

# Download and install the Texinfo files for the latest stable version
WORKDIR /root/logtalk/docs/handbook
RUN curl -O https://logtalk.org/docs/handbook/TheLogtalkHandbook-${LOGTALK_TEXINFO_VERSION}.info \
    && cd /root/logtalk/docs/apis \
    && curl -O https://logtalk.org/docs/apis/LogtalkAPIs-${LOGTALK_TEXINFO_VERSION}.info

# Download required JAR files for the apache_poi example
RUN cd /usr/local/share/logtalk/examples/apache_poi/jars \
    && curl -OL https://repo1.maven.org/maven2/commons-codec/commons-codec/1.18.0/commons-codec-1.18.0.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/commons/commons-collections4/4.4/commons-collections4-4.4.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/commons/commons-compress/1.27.1/commons-compress-1.27.1.jar \
    && curl -OL https://repo1.maven.org/maven2/commons-io/commons-io/2.19.0/commons-io-2.19.0.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/commons/commons-math3/3.6.1/commons-math3-3.6.1.jar \
    && curl -OL https://repo1.maven.org/maven2/org/lucee/curvesapi/1.6.0/curvesapi-1.6.0.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/logging/log4j/log4j-api/2.24.3/log4j-api-2.24.3.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/logging/log4j/log4j-core/2.24.3/log4j-core-2.24.3.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/poi/poi/5.4.1/poi-5.4.1.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/poi/poi-excelant/5.4.1/poi-excelant-5.4.1.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/poi/poi-ooxml/5.4.1/poi-ooxml-5.4.1.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/poi/poi-ooxml-full/5.4.1/poi-ooxml-full-5.4.1.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/poi/poi-ooxml-schemas/4.1.2/poi-ooxml-schemas-4.1.2.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/poi/poi-scratchpad/5.4.1/poi-scratchpad-5.4.1.jar \
    && curl -OL https://repo1.maven.org/maven2/com/zaxxer/SparseBitSet/1.3/SparseBitSet-1.3.jar \
    && curl -OL https://repo1.maven.org/maven2/org/apache/xmlbeans/xmlbeans/5.3.0/xmlbeans-5.3.0.jar

# Download required JAR files for the clustering example
RUN cd /usr/local/share/logtalk/examples/clustering/jars \
    && curl -OL https://repo1.maven.org/maven2/org/apache/commons/commons-math3/3.6.1/commons-math3-3.6.1.jar

# Download required JAR files for the document_converter example
RUN cd /usr/local/share/logtalk/examples/document_converter/jars \
    && curl -OL https://repo1.maven.org/maven2/org/apache/tika/tika-app/2.8.0/tika-app-2.8.0.jar

# Create the LOGTALKUSER directory for the root user
RUN logtalk_user_setup

# Install d2
WORKDIR /downloads
RUN curl -fsSLO https://github.com/terrastruct/d2/releases/download/v0.10.1/d2-v0.10.1-linux-amd64.tar.gz \
    && tar -xzf d2-v0.10.1-linux-amd64.tar.gz \
    && make -sC "d2-v0.10.1" install \
    && rm -rf d2-v0.10.1-linux-amd64.tar.gz

# Install B-Prolog
WORKDIR /downloads
RUN if [ "$B_VERSION" != "none" ] ; then \
        curl -sL http://www.picat-lang.org/bprolog/download/bp${B_VERSION}_linux64.tar.gz | tar xz ; \
    fi
ENV PATH=$PATH:/downloads/BProlog/

# Install Ciao Prolog
WORKDIR /downloads
RUN if [ "$CIAO_VERSION" != "none" ] ; then \
        git clone --depth 1 --branch ${CIAO_VERSION} https://github.com/ciao-lang/ciao \
        && cd ciao \
        && ./ciao-boot.sh global-install \
        && rm -rf /downloads/ciao ; \
    fi

# Install CxProlog
WORKDIR /downloads
RUN if [ "$CX_VERSION" != "none" ] ; then \
        curl -sL http://ctp.di.fct.unl.pt/~amd/cxprolog/cxunix/cxprolog-${CX_VERSION}.src.tgz | tar xz \
        && cd cxprolog-${CX_VERSION} \
        && make install && make clean \
        && rm -rf /downloads/cxprolog-${CX_VERSION} ; \
    fi

# Install ECLiPSe
WORKDIR /downloads
RUN if [ "$ECLIPSE_VERSION" != "none" ] ; then \
        curl -O https://eclipseclp.org/Distribution/Builds/${ECLIPSE_VERSION}/src/eclipse_src.tgz \
        && curl -O http://eclipseclp.org/Distribution/Builds/${ECLIPSE_VERSION}/common/eclipse_doc.tgz \
        && curl -O https://eclipseclp.org/Distribution/Builds/${ECLIPSE_VERSION}/common/UNPACK \
        && chmod a+x UNPACK \
        && ./UNPACK \
        && cd Eclipse_${ECLIPSE_VERSION} && ./configure --without-tcl && make -f Makefile.x86_64_linux \
#        && echo -n "\n\n\n\n\n\n" | ./RUNME \
        && rm -f eclipse_src.tgz eclipse_doc.tgz ; \
    fi
ENV PATH=$PATH:/downloads/Eclipse_${ECLIPSE_VERSION}/bin/x86_64_linux

# Install GNU Prolog
WORKDIR /downloads
RUN if [ "$GNU_VERSION" != "none" ] ; then \
        git clone --depth 1 --branch ${GNU_VERSION} https://github.com/didoudiaz/gprolog \
        && cd gprolog/src \
        && ./configure --prefix=/usr/local --without-doc-dir --without-html-dir && make && make install && make distclean \
        && rm -rf /downloads/gprolog \
        && cd /usr/local/share/logtalk/scripts/embedding/gprolog \
        && ./gprolog_embed_logtalk.sh -c -n gplgtnc -s none -d /usr/local/bin -- --new-top-level --no-susp-warn ; \
    fi
ENV LOCALSZ=786432
ENV GLOBALSZ=3145728
ENV MAX_ATOM=524288
ENV TRAILSZ=262144

# Install Shumway Prolog
WORKDIR /downloads
RUN if [ "$SHUMWAY_VERSION" != "none" ] ; then \
        git clone --depth 1 --branch ${SHUMWAY_VERSION} https://github.com/gusbro/Shumway \
        && cd Shumway \
        && dotnet build -c Release Shumway.slnx -p:ShumwayReadyToRun=false ; \
    fi
ENV PATH=$PATH:/downloads/Shumway/dist/Release

# Install SWI-Prolog
WORKDIR /downloads
RUN if [ "$SWI_VERSION" != "none" ] ; then \
        git clone --depth 1 --branch ${SWI_VERSION} https://github.com/SWI-Prolog/swipl-devel.git \
        && cd swipl-devel \
        && git submodule update --init --depth 1 \
        && mkdir -p build \
        && cd build \
        && cmake -DCMAKE_BUILD_TYPE=PGO -DINSTALL_DOCUMENTATION=OFF -DBUILD_PDF_DOCUMENTATION=OFF -DCMAKE_INSTALL_PREFIX=/usr/local -G Ninja .. \
        && ninja && ninja install && ninja clean \
        && rm -rf /downloads/swipl-devel ; \
    fi

# Install Tau Prolog
WORKDIR /downloads
RUN if [ "$TAU_VERSION" != "none" ] ; then \
        apt-get update \
        && apt-get install --no-install-recommends -y nodejs npm \
        && npm install -g readline-sync \
        && npm install -g tau-prolog@${TAU_VERSION} \
        && rm -rf /var/lib/apt/lists/* ; \
    fi
ENV NODE_PATH=/usr/local/lib/node_modules

# Install Trealla Prolog
WORKDIR /downloads
RUN if [ "$TREALLA_VERSION" != "none" ] ; then \
        git clone --depth 1 --branch ${TREALLA_VERSION} https://github.com/trealla-prolog/trealla \
        && cd trealla \
        && make clean && make ; \
    fi
ENV PATH=$PATH:/downloads/trealla

# Install XSB
WORKDIR /downloads
RUN if [ "$XSB_VERSION" != "none" ] ; then \
        git clone --depth 1 --branch ${XSB_VERSION} https://git.code.sf.net/p/xsb/code xsb \
        && cd xsb/XSB/build \
        && ./configure && ./makexsb && ./makexsb clean ; \
    fi
ENV PATH=$PATH:/downloads/xsb/XSB/bin

# Install YAP
WORKDIR /downloads
RUN if [ "$YAP_VERSION" != "none" ] ; then \
        git clone --depth 1 --branch ${YAP_VERSION} https://github.com/vscosta/yap \
        && mkdir -p yap/build \
        && cd yap/build \
        && cmake -DCMAKE_INSTALL_PREFIX=/usr/local .. \
        && make && make install && make clean \
        && rm -rf /downloads/yap ; \
    fi

# Add the Logtalk environment variables to .bashrc and .profile
RUN echo "export LOGTALKUSER=/root/logtalk" >> ~/.bashrc \
    && echo "export LOGTALKHOME=/usr/local/share/logtalk" >> ~/.bashrc \
    && echo "export LOGTALKUSER=/root/logtalk" >> ~/.profile \
    && echo "export LOGTALKHOME=/usr/local/share/logtalk" >> ~/.profile

# Define locales (required e.g. by Sphinx)
RUN apt-get update \
    && apt-get install --no-install-recommends -y locales locales-all \
    && rm -rf /var/lib/apt/lists/*
ENV LC_ALL=en_US.UTF-8
ENV LANG=en_US.UTF-8
ENV LANGUAGE=en_US.UTF-8

# Install support for man pages
RUN sed -i 's:^path-exclude=/usr/share/man:#path-exclude=/usr/share/man:' /etc/dpkg/dpkg.cfg.d/excludes \
    && apt-get update \
    && apt-get --yes upgrade \
    && apt-get install --no-install-recommends -y \
        apt-utils \
        dialog \
        manpages \
        manpages-posix \
        man-db \
    && rm -rf /var/lib/apt/lists/* \
    && rm -f /usr/bin/man \
    && dpkg-divert --quiet --remove --rename /usr/bin/man \
    && rm -f /usr/share/man/man1/sh.1.gz \
    && dpkg-divert --quiet --remove --rename /usr/share/man/man1/sh.1.gz

# Install SSH server
RUN apt-get update \
    && apt-get install --no-install-recommends -y openssh-server \
    && rm -rf /var/lib/apt/lists/* \
    && mkdir -p /var/run/sshd \
    && echo 'root:portable' | chpasswd \
    && sed -i 's/#PermitRootLogin prohibit-password/PermitRootLogin yes/' /etc/ssh/sshd_config \
    && sed -i 's/#PasswordAuthentication yes/PasswordAuthentication yes/' /etc/ssh/sshd_config
EXPOSE 22

# Copy the README.md into the image
WORKDIR /root
ADD README.md /root/README.md

WORKDIR /source
ENTRYPOINT ["sh", "-c", "service memcached start && redis-server --daemonize yes && exec bash"]
