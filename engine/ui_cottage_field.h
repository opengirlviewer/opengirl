#pragma once
// Cached Cottage panel field. The accepted status material keeps the original field.
// Model: model_hist24.py. No threads, I/O, per-frame generation or palette changes.
#include <algorithm>
#include <array>
#include <cmath>
#include <cstddef>
#include <numeric>
#include <vector>
namespace UiPick {
inline std::vector<float> MakeUniformCottageField(const std::vector<float>& original) {
    constexpr int side=512, blendWidth=24, window=24;
    constexpr std::size_t count=std::size_t(side)*side;
    if(original.size()!=count)return original;
    auto at=[](int y,int x){return std::size_t(y)*side+std::size_t(x);};
    std::vector<double> field(original.begin(),original.end());
    const double mean=std::accumulate(field.begin(),field.end(),0.0)/double(count);
    double variance=0;
    for(double v:field)variance+=(v-mean)*(v-mean);
    const double target=std::sqrt(variance/double(count));
    if(!(target>0))return original;
    // Pair the opposite margins smoothly; the photographic grain direction remains.
    for(int axis=0;axis<2;++axis)for(int k=0;k<blendWidth;++k){
        const double u=double(k)/(blendWidth-1);
        const double blend=.5*(1-u*u*(3-2*u));
        for(int j=0;j<side;++j){
            const auto a=axis==0?at(k,j):at(j,k);
            const auto b=axis==0?at(side-1-k,j):at(j,side-1-k);
            const double x=field[a],y=field[b];
            field[a]=x+(y-x)*blend;field[b]=y+(x-y)*blend;
        }
    }
    // Periodic, smoothly varying gain, never independent hard-edged band gains.
    for(int iteration=0;iteration<8;++iteration){
        for(int axis=0;axis<2;++axis){
            std::array<double,side> energy{},gain{};
            for(int y=0;y<side;++y)for(int x=0;x<side;++x){
                const double v=field[at(y,x)];
                energy[axis==0?y:x]+=v*v/double(side);
            }
            for(int i=0;i<side;++i){
                double smooth=0;
                for(int k=-11;k<=12;++k)smooth+=energy[(i+k+side)%side];
                gain[i]=target/std::sqrt((std::max)(smooth/window,1e-12));
            }
            double sum=0;
            for(int y=0;y<side;++y)for(int x=0;x<side;++x){
                double& v=field[at(y,x)];v*=gain[axis==0?y:x];sum+=v;
            }
            const double offset=sum/double(count);
            for(double& v:field)v-=offset;
        }
        for(double& v:field)v=(std::max)(-3.0,(std::min)(3.0,v));
    }
    for(int y=0;y<side;++y){
        const double v=(field[at(y,0)]+field[at(y,side-1)])*.5;
        field[at(y,0)]=field[at(y,side-1)]=v;
    }
    for(int x=0;x<side;++x){
        const double v=(field[at(0,x)]+field[at(side-1,x)])*.5;
        field[at(0,x)]=field[at(side-1,x)]=v;
    }
    // Preserve the EXACT original value histogram: mean/RMS and the colour mapping
    // for every material are unchanged, including quantization/contrast clamping.
    std::vector<std::size_t> order(count);
    std::iota(order.begin(),order.end(),std::size_t(0));
    std::stable_sort(order.begin(),order.end(),[&](std::size_t a,std::size_t b){return field[a]<field[b];});
    std::vector<float> sorted=original,result(count);
    std::sort(sorted.begin(),sorted.end());
    for(std::size_t i=0;i<count;++i)result[order[i]]=sorted[i];
    // A quantile tie may straddle two original values. Exchange with an interior
    // donor instead of inventing an edge value or changing the histogram.
    auto match=[&](std::size_t edge,float wanted){
        if(result[edge]==wanted)return true;
        std::size_t best=count;double distance=0;
        for(int y=1;y<side-1;++y)for(int x=1;x<side-1;++x){
            const auto i=at(y,x);
            if(result[i]!=wanted)continue;
            const double d=std::abs(field[i]-field[edge]);
            if(best==count||d<distance){best=i;distance=d;}
        }
        if(best==count)return false;
        std::swap(result[edge],result[best]);return true;
    };
    const float corner=result[at(0,0)];
    if(!match(at(0,side-1),corner)||!match(at(side-1,0),corner)||!match(at(side-1,side-1),corner))return original;
    for(int y=1;y<side-1;++y)if(!match(at(y,side-1),result[at(y,0)]))return original;
    for(int x=1;x<side-1;++x)if(!match(at(side-1,x),result[at(0,x)]))return original;
    return result;
}
} // namespace UiPick
