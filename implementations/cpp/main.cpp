#include <iostream>
#include <vector>
#include <deque>
#include <string>
#include <array>
#include <fstream>
#include <chrono>
#include <stdint.h>
#include <memory>
#include "include/json.hpp" // Assuming this path is correct

using json = nlohmann::json;
constexpr size_t TOPN=5;
const size_t CACHE_LINE_SIZE = 64;

struct Post
{
    std::string _id;
    std::string title;
    std::vector<std::string> tags;
};

template<typename T>
struct Deleter
{
    void operator()(T* p) const
    {
      // DO NOTHING
    }
};

struct RelatedPosts
{
    std::unique_ptr<std::string const, Deleter<std::string const>> _id;
    std::unique_ptr<std::vector<std::string> const, Deleter<std::vector<std::string> const>> tags;
    std::array<std::unique_ptr<Post const, Deleter<Post const>>, TOPN> related;
};

void to_json(json &j, const RelatedPosts &rp)
{
    j = json{{"_id", *rp._id}, {"tags", *rp.tags}};
    json related;
    for (auto &post : rp.related)
    {
        json p;
        p["_id"] = post->_id;
        p["title"] = post->title;
        p["tags"] = post->tags;
        related.push_back(p);
    }
    j["related"] = related;
}

using TagMap = std::unordered_map<std::string, std::unique_ptr<std::vector<uint8_t*>>>;

struct TagPost {
  std::unique_ptr<Post const, Deleter<Post const>> post;
  std::vector<std::unique_ptr<std::vector<uint8_t*>, Deleter<std::vector<uint8_t*>>>> tags;
};

// Store direct pointers to each post's count byte (D v2-style pointer lists)
// so the hot loop avoids index lookups and bounds checks.
void create_tagPost(std::deque<Post> const& posts, std::vector<uint8_t>& taggedPostCount, std::vector<TagPost>& tps, TagMap& tm) {
  for (size_t i = 0; i < posts.size(); ++i) {
      auto& tp = tps.at(i) ;
      tp.post = std::move(std::unique_ptr<Post const, Deleter<Post const>>(&(posts.at(i))));

      for (auto const&tag : posts.at(i).tags)
      {
          std::vector<uint8_t*>* vp = nullptr;
          auto it = tm.find(tag);

          if (it == tm.end()) {
            auto p = tm.insert({tag, std::make_unique<std::vector<uint8_t*>>()});
            p.first->second->emplace_back(&taggedPostCount[i]);
            vp = p.first->second.get();
          }
          else {
            it->second->emplace_back(&taggedPostCount[i]);
            vp = it->second.get();
          }
          tp.tags.emplace_back(vp);
      }
  }
}

std::deque<Post> read_posts(){
    std::ifstream file("../../posts.json");
    if (!file.is_open())
    {
        std::cerr << "Could not open the file.\n";
        throw std::runtime_error("Could not open file!");
    }

    json j;
    file >> j;
    std::deque<Post> posts;

    for (const auto &post : j)
    {
        Post p;
        p._id = post["_id"].get<std::string>();
        p.title = post["title"].get<std::string>();
        p.tags = post["tags"].get<std::vector<std::string>>();
        posts.push_back(p);
    }
    return posts;
}

void do_work(size_t b, size_t e, std::vector<TagPost>const& posts,  std::vector<RelatedPosts>& allRelatedPosts, std::vector<uint8_t>& taggedPostCount)
{
    for (size_t i = b; i < e; ++i)
    {
        std::memset(taggedPostCount.data(), 0, posts.size());
        const TagPost& p = posts.at(i);
        RelatedPosts& relatedPost = allRelatedPosts.at(i);
        relatedPost._id = std::move(std::unique_ptr<std::string const, Deleter<std::string const>>(&p.post->_id));
        relatedPost.tags = std::move(std::unique_ptr<std::vector<std::string> const, Deleter<std::vector<std::string> const>>(&p.post->tags));

        for (const auto &tag : p.tags)
        {
            for (auto* ptr : *tag)
            {
                *ptr += 1;
            }
        }

        taggedPostCount.at(i) = 0;

        std::array<std::pair<uint8_t, int>, TOPN> top5{};
        uint8_t minTags = 0;

        //  custom priority queue to find top N
        for (size_t j = 0; j < taggedPostCount.size(); j += CACHE_LINE_SIZE)
        {
            auto b = j;
            auto e = b + CACHE_LINE_SIZE;
            if (e > taggedPostCount.size()) {
              e = taggedPostCount.size();
            }

            auto isTop{false};
            for (size_t x = b; x < e; x++) {
                isTop |= taggedPostCount.at(x) > minTags;
            }

            if (isTop) {
                for (size_t x = b; x < e; x++) {
                    uint8_t count = taggedPostCount.at(x);

                    if (count > minTags)
                    {
                        int upperBound = 3;
                        while (upperBound >= 0 && count > top5.at(upperBound).first)
                        {
                            top5.at(upperBound + 1) = top5.at(upperBound);
                            upperBound -= 1;
                        }

                        top5.at(upperBound + 1) = {count, x};
                        minTags = top5.at(4).first;
                    }
                }
            }
        }

        for (size_t i = 0; i < 5; ++i) {
            relatedPost.related.at(i) = std::move(std::unique_ptr<Post const, Deleter<Post const>>(posts.at(top5.at(i).second).post.get()));
        }
    }
}

void write(std::vector<RelatedPosts>const & allRelatedPosts){
    json j_array = json::array();
    for (const auto &rp : allRelatedPosts)
    {
        json j;
        to_json(j, rp);
        j_array.push_back(j);
    }

    std::ofstream out("../../related_posts_cpp.json");
    if (out.is_open())
    {
        out << j_array.dump(4);
        out.close();
    }
}

int main()
{
    auto const posts = read_posts();

    auto const start = std::chrono::high_resolution_clock::now();

    std::vector<TagPost> tps(posts.size());
    std::vector<uint8_t> taggedPostCount(posts.size());
    TagMap tmap;
    create_tagPost(posts, taggedPostCount, tps, tmap);

    std::vector<RelatedPosts> allRelatedPosts(posts.size());
    do_work(0, tps.size(), tps, allRelatedPosts, taggedPostCount);

    auto const end = std::chrono::high_resolution_clock::now();
    auto const elapsed = std::chrono::duration_cast<std::chrono::milliseconds>(end - start);

    std::cout << "Processing time (w/o IO): " << elapsed.count() << " ms\n";

    write(allRelatedPosts);

    return 0;
}