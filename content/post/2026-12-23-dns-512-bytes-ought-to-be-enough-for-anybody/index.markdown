---
title: 'DNS: 512 Bytes Ought to Be Enough for Anybody'
author: Greg Foletta
date: '2026-12-23'
categories: []
tags: []
---



I'm a regular listener of the cybersecurity podcasts created by [Risky Business](https://risky.biz/podcasts/), however I do find that at times their takes can be blunt. I was listening to an [episode](https://risky.biz/RB863/) earlier this month where they were discussing the recent panic around frontier models breaking existing crypto, and some of the potential logistical challenges around moving to post-quantum cryptography. My ears pricked up when one of the hosts, Patrick, briefly mentioned DNS and DNSSEC. Here's the section in full from the 9:43 mark:

> You've got DNSSEC, but I think that's hilarious because if this manages to actually finally kill DNSSEC, it will have all been worth it, right?
>
> And the issue, of course, with DNSSEC is that there is a size constraint on UDP.
>
> So according to the DNS RFC, it caps messages at 512 bytes to fit within the minimum 576 byte IPV4 reassembly buffer and so on.
>
> So do we rewrite DNS and DNSSEC to deal with longer signatures and kill off UDP or do we kill off DNSSEC?
>
> I think I know which one of those is more likely, if I'm honest, considering DNSSEC just hasn't got there.

The 512 byte limit and the subsequent claims following from that didn't sit right with me. From experience I didn't believe this was the case, but I also couldn't recall the exact details. So here's my chance for a little good-natured persnicketiness, while also making sure I've got my own facts straight.

# Does the Limit Still Apply?

Look at lines two and three in the quote above, which claim that there is a 512 byte size limit to DNS. To be fair Patrick is somewhat correct in this, but only in the world as it was 25 years ago. Let's do some RFC spelunking and go through some of the history.

The original [DNS RFC 1035](https://www.rfc-editor.org/info/rfc1035/#section-4.2.1) published in 1987 does specify that:

>Messages carried by UDP are restricted to 512 bytes

A casual read of this may seem to imply this is a UDP limitation, and I believe I can recall casual conversations where people have mistakenly inferred that *any UDP* datagram cannot be larger than 512 bytes. But if we read the [UDP RFC 768](https://www.rfc-editor.org/info/rfc768/) published in 1980, its very brief three pages make no mention of any datagram size limitation.

We need to go further down the stack to the [IPv4 RFC 791](https://www.rfc-editor.org/info/rfc791/#section-3.1), published in 1981, to find where this limitation came from. It states in section 3.1 that:

>All hosts must be prepared to accept datagrams of up to 576 octets (whether they arrive whole or in fragments).
>It is recommended that hosts only send datagrams larger than 576 octets if they have assurance that the destination is prepared to accept the larger datagrams

So in the glory days of the late 80s, Patrick's assertion is spot on: DNS was capped at 512 bytes over UDP, and it was based on the IPv4 reassembly buffer, or rather what the minimum reassembly buffer of a host must have been.

But this 512 limit is only for UDP. According to the DNS RFC if a server could not fit a full DNS response into 512 bytes, it would fit what it could and set the *truncated* bit in the header. While the original DNS RFC didn't specify what to do after receiving a truncated response, the subsequent [RFC 1123](https://www.rfc-editor.org/info/rfc1123/) in 1989 notes that:

>If the Answer section of the response is truncated and if the requester supports TCP, it SHOULD try the query again using TCP

So looking back on the quote, and perhaps ignoring a clunky protocol switch and differing implementation behaviour, even in the 90s it should have been possible to receive DNS responses larger than 512 bytes.

# Rewriting DNS?

In the fourth line of the quote Patrick mentions the need to rewrite DNS and DNSSEC to support longer signatures. A quarter of a century ago the DNS protocol was having growing pains, and that's exactly what happened. [RFC 2671 - Extension Mechanisms for DNS (EDNS0)](https://www.rfc-editor.org/info/rfc2671/) was released in 1999 (obsoleted by [RFC6891](https://www.rfc-editor.org/info/rfc6891/)), and the 512 byte limit was one of the issues it addressed.

EDNS created an "OPT" pseudo resource record that could be added to the *additional data* section of a request or response. The sender's UDP payload size is encoded within the *CLASS* field of this resource record. In section 4.5 the RFC states:

>The sender's UDP payload size (which OPT stores in the RR CLASS field) is the number of octets of the largest UDP payload that can be reassembled and delivered in the sender's network stack.
>
>Note that path MTU, with or without fragmentation, may be smaller than this.
     
We can see what a server responds with in the OPT PSEUDOSECTION of dig. You'll see that this Cloudflare recursive resolver's limit is 1232 bytes:


``` bash
dig +nostats @1.1.1.1 blog.foletta.net 
```

```

; <<>> DiG 9.20.24-1ubuntu0.5-Ubuntu <<>> +nostats @1.1.1.1 blog.foletta.net
; (1 server found)
;; global options: +cmd
;; Got answer:
;; ->>HEADER<<- opcode: QUERY, status: NOERROR, id: 46356
;; flags: qr rd ra; QUERY: 1, ANSWER: 2, AUTHORITY: 0, ADDITIONAL: 1

;; OPT PSEUDOSECTION:
; EDNS: version: 0, flags:; udp: 1232
;; QUESTION SECTION:
;blog.foletta.net.		IN	A

;; ANSWER SECTION:
blog.foletta.net.	85	IN	A	16.179.249.222
blog.foletta.net.	85	IN	A	54.253.94.210
```
So EDNS gave DNS the ability to send larger UDP messages, but what was the overlap with DNSSEC? According to [RFC 4035: Protocol Modifications for the DNS Security Extensions](https://www.rfc-editor.org/info/rfc4035/#section-4.1) published in 2005, and which obsoleted the earlier DNSSEC RFC 2535 from 1999:

>A security-aware resolver MUST include an EDNS ([RFC2671]) OPT pseudo-RR with the DO ([RFC3225]) bit set when sending queries.
>
>A security-aware resolver MUST support a message size of at least 1220 octets, SHOULD support a message size of 4000 octets, and MUST use the "sender's UDP payload size" field in the EDNS OPT pseudo-RR to advertise the message size that it is willing to accept.

So DNSSEC as we use and deploy it today has always required EDNS, and thus the 512 byte limit never applied to it.

# Implementations and Fragmentation Issues 

We've been focusing in on the RFCs, but in a similar vein to ["the map is not the territory"](https://en.wikipedia.org/wiki/Map%E2%80%93territory_relation), the RFC is not the implementation. So let's take a look at how some of the implementations handled EDNS, and the choices they made.

The EDNS UDP payload size can be considered an analog of the MSS option field in TCP. However whereas the TCP MSS has generally been derived from the MTU of the link, for a long time the UDP announcement was much larger and arbitrary.

EDNS was added to glibc back in 2007, and it initially used a [1024](https://github.com/bminor/glibc/blob/2bbb7d5b3c517956e95e5827037a76cbc39a20c8/resolv/nss_dns/dns-host.c#L186) byte buffer. BIND added it in 1999 and chose a [hard coded 2048](https://github.com/isc-projects/bind9/commit/3d3a9152d8), moving to a default but configurable [4096](https://github.com/isc-projects/bind9/blob/e2fb08b85de8158fe6b71008311e3d98104b92a6/bin/named/config.c#L94) in 2003. Windows is all over the place as you'd expect. [This page](https://learn.microsoft.com/en-us/openspecs/windows_protocols/ms-dnsp/4a9a3ba3-10eb-430e-b157-1fed0aaf85a5#Appendix_A_176) notes that the default is 1280 on Windows 2003 and 2008 (although disabled by default), with 2008 R2 [enabling it by default](https://learn.microsoft.com/es-es/previous-versions/windows/it-pro/windows-server-2008-R2-and-2008/dn308539(v=ws.10)), but changing the payload size to 4000.

These increased DNS sizes lead to some downsides, specifically the possibility of IPv4 fragmentation of DNS, and thus new [fragmentation attacks](https://ripe67.ripe.net/presentations/240-ipfragattack.pdf). In response, coordination between DNS vendors and operators occurred to reduce the announced value so as to not cause fragmentation. You can read more about this on the [DNS Flag Day 2020](https://www.dnsflagday.net/2020/) site. Glibc was [updated in 2017](https://github.com/bminor/glibc/commit/e14a27723cc3a154d67f3f26e719d08c0ba9ad25), changing the default to 1200 (clamped between 512 and 1200 based on the caller's buffer size), and BIND [in 2020](https://github.com/isc-projects/bind9/commit/bb990030d3) changed the default to 1232 (configurable, clamped between 512 and 4096).

The consensus is to use a buffer size of 1232 bytes to avoid fragmentation on *most* networks. This is derived from IPv6's [minimum 1280 MTU requirement](https://datatracker.ietf.org/doc/html/rfc2460#section-5), minus 40 bytes of IPv6 header, and 8 bytes of UDP header. See [Defragmenting DNS](https://indico.dns-oarc.net/event/36/contributions/776/attachments/754/1277/DefragDNS-Axel_Koolhaas-Tjeerd_Slokker.pdf) for quantitative investigations that happened in 2020.

# DNSSEC in the PQC Era

So we end up back at a point where DNS can support large message sizes, but we've all agreed it shouldn't send them over UDP due to the security risks. So while Patrick's 512 bytes limitation is incorrect, there are significant challenges with DNSSEC using post-quantum signatures. 

As an example, contrast a standard ECDSA P-256 DNSSEC signature, which is only 64 bytes, against the post-quantum and NIST standardised ML-DSA-44, which would be 2,420 bytes. This is way outside of the post-flag day agreed 1232. 

Interestingly the "rewrite" of DNS he mentioned isn't what's required, but we may need to circle back to DNS's origins and move to a world where requests/responses over TCP become commonplace. The current [ML-DSA DNSSEC IETF individual draft](https://datatracker.ietf.org/doc/draft-westerbaan-dnssec-mldsa/) explicitly calls this out:

>The DNSKEY and RRSIG resource records associated with this algorithm are large enough to cause most or all DNS responses that include those records to require transport over TCP.

I would also recommend reading [this recent post](https://blog.apnic.net/2026/11/09/the-dos-and-donts-of-post-quantum-dnssec/) (Nov 2026) from Geoff Huston at APNIC, which goes over some of the same history I've gone over in this post[^1], and discusses in detail some of the PQC DNSSEC considerations. I'd also refer you to  his and others' IETF draft [Clearing the DO bit for DNSSEC](https://datatracker.ietf.org/doc/draft-wagope-dnsop-do-bit/), which details some of the nuances about moving to TCP at scale with DNSSEC.

[^1]: I assure you I only found this after almost completing this entire post

# Has DNSSEC Got There?

The final comment, that DNSSEC "just hasn't got there", is mostly true, but the uptake is asymmetrical. [APNIC DNSSEC statistics](https://stats.labs.apnic.net/dnssec) show around 50% of users sit behind resolvers doing some sort of validation. But [Cloudflare Radar](https://radar.cloudflare.com/dns) shows only 6.8% of responses from 1.1.1.1 validate as secure. It's the zone owners who aren't making the effort to implement DNSSEC.

# Devil is in the Details

Looking back at the quote from the podcast, there are specific details that are wrong, but the general sentiment is mostly correct. Post-quantum signatures will be difficult for DNS and DNSSEC, and it will be because of UDP size limits. But the limit isn't 512. Likewise, DNSSEC has failed to get zone owners on board, and thus end-to-end secured queries are low. I can understand the feeling that it just needs to be 'killed'. 

You're not going to go into exquisite (or excruciating, depending on your perspective) details about the history or inner workings of DNS on a 60 minute podcast. But I've got a bugbear for historical facts (512 byte DNS) that are no longer relevant, yet continue to permeate through my industry. A slight peccadillo, and Risky Business will not be leaving my podcast feed anytime soon.







