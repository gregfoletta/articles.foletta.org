---
title: 'DNS: 512 Bytes Ought to Be Enough for Anybody'
author: Greg Foletta
date: '2026-12-22'
categories: []
tags: []
---

I'm a big fan of the [Risky Business Podcasts](https://risky.biz/podcasts/), however at times I can find their takes a little sanctimonious. In an [episode](https://risky.biz/RB863/) earlier this month they were discussing the recent panic around frontier models breaking existing crypto, and some of the potential logistical challenges around moving to post-quantum crypography. My ears pricked up when I heard Patrick discuss something very close to my heart: DNS. Here's the quote in full (at the 9:43 mark):  

> You've got DNSSEC, but I think that's hilarious because if this manages to actually finally kill DNSSEC, it will have all been worth it, right?
> And the issue, of course, with DNSSEC is that there is a size constraint on UDP.
>
> So according to the DNS RFC, it caps messages at 512 bytes to fit within the minimum 576 byte IPV4 reassembly buffer and so on.
> So do we rewrite DNS and DNSSEC to deal with longer signatures and kill off UDP or do we kill off DNSSEC?
>
> I think I know which one of those is more likely, if I'm honest, considering DNSSEC just hasn't got there.

As I rub my hands together with glee I know: here's my chance for a little, good-natured, persnickettyness. But it's also a chance to consolidate a few topics that I've never dived deep on, and also think about how post-quantum will work in this instance.S

# Size Limits Down the Layers

To be fair, Patrick was somewhat correct, but let's do a bit more RFC spelunking to extract the finer details. The original [DNS RFC 1035](https://www.rfc-editor.org/info/rfc1035/#section-4.2.1) does specify that *"Messages carried by UDP are restricted to 512 bytes"*. A casual read of this may seem to imply this is UDP limitation, and I believe I can recall casual conversations where people have mistakenly inferred that that any *UDP* cannot be larger that 512 bytes. A read of the [UDP RFC 768](https://www.rfc-editor.org/info/rfc768/) makes no mention of any datagram size limitation of UDP.

We need to go down the stack to the [IPv4 RFC 791](https://www.rfc-editor.org/info/rfc791/#section-3.1) to find where this limitation came from. It states that *"All hosts must be prepared to accept datagrams of up to 576 octets (whether they arrive whole or in fragments).  It is recommended that hosts only send datagrams larger than 576 octets if they have assurance that the destination is prepared to accept the larger datagrams"*. So the DNS RFC's size limitation is actually based on the minimum single IP packet a host must be able to accept.

The largest IPv4 header with all the options is 60 bytes. Adding in the 8 byte UDP header, that gives a maximum of 512 + 60 + 8 = 580, which is over the 576 limit. Seeing 60 bytes of IP options in the wild is not impossible, but wildly improbable.

And let's not forget this 512 limit is only for UDP. If a server could not fit a full DNS response 512 bytes, it would fit what it could, and set the *truncated* bit in the header. The original DNS RFC 1035 didn't specify what to do after receiving a truncated response, but the subsequent [RFC 1123](https://www.rfc-editor.org/info/rfc1123/) in 1989 notes that *"If the Answer section of the response is truncated and if the requester supports TCP, it SHOULD try the query again using TCP"*. So looking back on the quote, and perhaps ignoring a clunky protocol switch and likely patchy support, even in the 90s it was possible receive DNS responses larger than 512 bytes.

# Rewriting DNS?

In the fourth line of the quote Patrick mentions the need to rewrite DNS to support longer signatures. Well about a quarter of a century ago the DNS protocol was having growing pains, and that's exactly what happened. [RFC 2671 - Extension Mechanisms for DNS (EDNS0)](https://www.rfc-editor.org/info/rfc2671/) was released in 1999, with noting that

>The maximum allowable size of a DNS Message is fixed.  Many of DNS's protocol limits are too small for uses which are or which are desired to become common.  There is no way for implementations to advertise their capabilities

EDNS created an "OPT" pseudo resource record that could be added to the *additional data* section of a request or response. The sender's UDP payload size is encoded Within the *CLASS* section of this resource record. This in effect becomes an analog of the MSS option field in TCP. However where the TCP MSS has generally been derived from the MTU of the link, for a long time the UDP announcement was much larger and arbitrary. For instance, glibc's first EDNS implementation in 2007 used [1024](https://github.com/bminor/glibc/blob/2bbb7d5b3c517956e95e5827037a76cbc39a20c8/resolv/nss_dns/dns-host.c#L186). Bind started with a [hard coded 2048](https://github.com/isc-projects/bind9/commit/3d3a9152d8) in its first implementation in 1999, moving to a default but configurable [4096](https://github.com/isc-projects/bind9/blob/e2fb08b85de8158fe6b71008311e3d98104b92a6/bin/named/server.c#L745) in 2003.

One problem - raising the size from 512 - was resolved, however new [fragmentation attacks](https://ripe67.ripe.net/presentations/240-ipfragattack.pdf) were introduced, not helped by these announced EDNS payload sizes. In response, coordination between DNS vendors and operators occurred to reduce the the announced value so as to not cause fragmentation. You can read more about this on the [DNS Flag Day 2020](https://www.dnsflagday.net/2020/) site. The now general consensus is to use a buffer size of 1232 bytes to avoid fragmentation on *most* networks. See [Defragmenting DNS](https://indico.dns-oarc.net/event/36/contributions/776/attachments/754/1277/DefragDNS-Axel_Koolhaas-Tjeerd_Slokker.pdf) for quantative investations that happened in 2020.

# DNSSEC in the PQC Era

There is no doubt that both public key lengths and signature lengths are going to pose a challenge to DNSSEC in the future. To contrast, a standard ECDSA P-256 DNSSEC signature is only 64 bytes, compared to ML-DSA-44, which would be 2,420. This does go though to some of the confusion and conflation that's out there at the moment. The move in the industry to PQC is *primarily* driven by the risk of harvest now / decrypt later (HNDL) attacks, where encrypted traffic is hoarded and potentially decrypted once quantum computers become more capable. But DNSSEC is a signing, not an encryption, so this attack is not relevant. The main risk is frontier AI models breaking current signing algorithms, thereby putting at risk the integrity of these DNSSEC signed records.

Insterestingly it's not a "rewrite" of DNS that was mentioned that's going to be required, but rather a circling back to DNS's origins and a move back to a world where requests/responses over TCP become commonplace. The current [ML-DSA DNSSEC IETF draft](https://datatracker.ietf.org/doc/draft-westerbaan-dnssec-mldsa/) explicitly calls this out:

>The DNSKEY and RRSIG resource records associated with this algorithm are large enough to cause most or all DNS responses that include those records to require transport over TCP.

I would also recommend reading [this recent post](https://blog.apnic.net/2026/11/09/the-dos-and-donts-of-post-quantum-dnssec/) (Nov 2026) from Geoff Huston at APNIC, which goes over some of the same history I've gone over in this post^[I assure you I only found this after almost completing this entire post], and discussed in detail some of the PQC DNSSEC considerations. I'd also refer you he and other's IETF draft [Clearing the DO bit for DNSSEC](https://datatracker.ietf.org/doc/draft-wagope-dnsop-do-bit/), which discussed some of the nuances about moving to TCP at scale with DNSSEC.

# Living by the Sword

Looking back at the quote from the podcast, is there a little kernel of truth in it? Maybe. And look I understand you're not going to go into exquisite (or excrutiating, depending on your perspective) details about the history or inner workings of DNS on a 30 minute podcast. But I suppose what bugs me are the same old I.T. tropes ("DNSSEC is a self-inflicted denial of service", "Perl is line noise!", etc) that get pulled out...







