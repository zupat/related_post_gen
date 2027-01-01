#include <chrono>
#include <cstdint>
#include <fstream>
#include <iostream>
#include <stdexcept>
#include <string>
#include <vector>

#include "../cpp/include/json.hpp"

using json = nlohmann::json;

static constexpr size_t TOPN = 5;

struct Post {
    std::string _id;
    std::string title;
    std::vector<std::string> tags;
};

extern "C" void compute_related_x86_64(
    uint32_t num_posts,
    const uint32_t* post_tag_offsets,
    const char* const* tag_ptrs,
    const uint32_t* tag_lens,
    uint32_t* out_top5
);

static std::vector<Post> read_posts() {
    std::ifstream file("../../posts.json");
    if (!file.is_open()) {
        std::cerr << "Could not open ../../posts.json\n";
        throw std::runtime_error("Could not open file!");
    }

    json j;
    file >> j;

    std::vector<Post> posts;
    posts.reserve(j.size());
    for (const auto& item : j) {
        Post p;
        p._id = item["_id"].get<std::string>();
        p.title = item["title"].get<std::string>();
        p.tags = item["tags"].get<std::vector<std::string>>();
        posts.push_back(std::move(p));
    }
    return posts;
}

static void write_related(const std::vector<Post>& posts, const std::vector<uint32_t>& out_top5) {
    json j_array = json::array();
    const size_t n = posts.size();
    for (size_t i = 0; i < n; ++i) {
        json rel = json::array();
        const size_t base = i * TOPN;
        for (size_t k = 0; k < TOPN; ++k) {
            const Post& rp = posts[out_top5[base + k]];
            rel.push_back(json{
                {"_id", rp._id},
                {"title", rp.title},
                {"tags", rp.tags},
            });
        }
        j_array.push_back(json{
            {"_id", posts[i]._id},
            {"tags", posts[i].tags},
            {"related", std::move(rel)},
        });
    }

    std::ofstream out("../../related_posts_x86_asm.json");
    if (!out.is_open()) {
        std::cerr << "Could not open ../../related_posts_x86_asm.json for writing\n";
        throw std::runtime_error("Could not write output file!");
    }
    out << j_array.dump(4);
}

int main() {
    const auto posts = read_posts();
    const uint32_t num_posts = static_cast<uint32_t>(posts.size());

    // Flatten raw UTF-8 tag strings into C-friendly arrays (no hashing/mapping here).
    std::vector<uint32_t> post_tag_offsets;
    post_tag_offsets.reserve(num_posts + 1);
    size_t total_tags = 0;
    for (const auto& p : posts) {
        total_tags += p.tags.size();
    }

    std::vector<const char*> tag_ptrs;
    std::vector<uint32_t> tag_lens;
    tag_ptrs.reserve(total_tags);
    tag_lens.reserve(total_tags);

    post_tag_offsets.push_back(0);
    for (const auto& p : posts) {
        for (const auto& t : p.tags) {
            tag_ptrs.push_back(t.data());
            tag_lens.push_back(static_cast<uint32_t>(t.size()));
        }
        post_tag_offsets.push_back(static_cast<uint32_t>(tag_ptrs.size()));
    }

    std::vector<uint32_t> out_top5(static_cast<size_t>(num_posts) * TOPN, 0);

    const auto start = std::chrono::steady_clock::now();

    compute_related_x86_64(
        num_posts,
        post_tag_offsets.data(),
        tag_ptrs.data(),
        tag_lens.data(),
        out_top5.data()
    );

    const auto end = std::chrono::steady_clock::now();
    const double elapsed_ms =
        std::chrono::duration<double, std::milli>(end - start).count();

    std::cout << "Processing time (w/o IO): " << elapsed_ms << "ms\n";

    write_related(posts, out_top5);
    return 0;
}
