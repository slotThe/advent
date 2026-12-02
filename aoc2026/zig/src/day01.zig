const std=@import("std");

const Cnt = struct{v:u64, c:u64};

fn comp(_:void, x:Cnt, y:Cnt) bool { return x.c > y.c; }

pub fn main() !void {
    var ls = std.mem.tokenizeAny(u8, @embedFile("../inputs/day01.txt"), "\n");
    var inp:[1000]u64=@splat(0); var cnt:[1000]Cnt=@splat(.{.v=0,.c=0});
    while(ls.next())|l|{ const i=try std.fmt.parseInt(u64,l,10); inp[i]+=1; }
    var n:u64=0;for(0..1000)|i|{if(inp[i]!=0){cnt[n]=.{.v=i,.c=inp[i]}; n+=1;}}
    std.mem.sort(Cnt,&cnt,{},comp);
    var k:u64=1;for(0..3)|i|k*=cnt[i].v    ; std.debug.print("{d}\n", .{k});
            k=1;for(0..3)|i|k*=cnt[n-1-i].v; std.debug.print("{d}\n", .{k});
}
