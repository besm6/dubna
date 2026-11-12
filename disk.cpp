//
// Disk unit for BESM-6.
//
// Copyright (c) 2023 Serge Vakulenko
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.
//
#include <fcntl.h>
#include <sys/stat.h>
#include <unistd.h>

#include <algorithm>
#include <cstring>
#include <filesystem>
#include <iostream>
#include <vector>

#include "cosy.h"
#include "machine.h"

namespace {

std::string zone_bounds_message(const char *medium, unsigned zone, unsigned max_zones,
                                const std::string &location = {})
{
    std::string msg = "Zone " + to_octal(zone) + " exceeds " + medium;
    if (!location.empty())
        msg += " for '" + location + "'";
    msg += ": valid zones are 0.." + to_octal(max_zones > 0 ? max_zones - 1 : 0);
    msg += " (" + std::to_string(max_zones) + " zones)";
    return msg;
}

} // namespace

//
// Open binary image as disk.
//
Disk::Disk(Word id, Memory &m, const std::string &p, bool wp, unsigned offset)
    : volume_id(id), memory(m), path(p), write_permit(wp), file_offset(offset)
{
    // Open file.
    int open_flag   = write_permit ? O_RDWR : O_RDONLY;
    file_descriptor = open(path.c_str(), open_flag);
    if (file_descriptor < 0)
        throw std::runtime_error("Cannot open " + path +
                                 (write_permit ? " for write" : " for read"));

    // Get file size.
    struct stat stat;
    fstat(file_descriptor, &stat);
    if (volume_id != 0) {
        // Tape/disk image in SIMH format.
        num_zones = stat.st_size / DISK_ZONE_NWORDS;
    } else {
        // File mounted by *FILE card.
        if (write_permit) {
            // Write access - assume size of 1024 zones.
            num_zones = 02000;
        } else {
            // Read only access.
            num_zones = stat.st_size / PAGE_NBYTES;
        }
    }
}

//
// Open temporary file as disk.
//
Disk::Disk(Word id, Memory &m, const std::string &p, unsigned nz)
    : volume_id(id), memory(m), path(p + ".@XXXXXX"), write_permit(true), num_zones(nz)
{
    // Create a unique file with name derived from template.
    file_descriptor = mkstemp(&path[0]);
    if (file_descriptor < 0)
        throw std::runtime_error("Cannot create " + path);
}

//
// Open embedded image as disk.
//
Disk::Disk(Word id, Memory &m, const unsigned char data[], unsigned nz)
    : volume_id(id), memory(m), num_zones(nz)
{
    embedded_data = data;
}

//
// Clone the disk.
//
Disk::Disk(const Disk &other)
    : volume_id(other.volume_id), memory(other.memory), path(other.path),
      write_permit(other.write_permit), num_zones(other.num_zones),
      embedded_data(other.embedded_data)
{
    // Duplicate the file descriptor.
    file_descriptor = dup(other.file_descriptor);
    if (file_descriptor < 0) {
        throw std::runtime_error("Cannot duplicate descriptor for " + other.path);
    }
}

// Close file in destructor.
Disk::~Disk()
{
    if (!embedded_data) {
        close(file_descriptor);
    }
}

//
// Remove temporary file.
//
void Disk::finish()
{
    if (volume_id == 0 && write_permit) {
        //
        // When file is mounted in write mode:
        // detect COSY format and convert it text.
        // If successful - remove the binary.
        //
        if (file_cosy_to_txt(path)) {
            remove_on_close = true;
        }
    }

    if (remove_on_close) {
        // Binary image was temporary and is no longer needed.
        std::filesystem::remove(path);
        remove_on_close = false;
    }
}

//
// Disk read: transfer data to memory.
//
void Disk::disk_to_memory(unsigned zone, unsigned sector, unsigned addr, unsigned nwords)
{
    if (embedded_data) {
        embedded_to_memory(zone, sector, addr, nwords);
    } else if (volume_id == 0) {
        file_to_memory(zone, sector, addr, nwords);
    } else {
        simh_to_memory(zone, sector, addr, nwords);
    }
}

//
// Disk write: transfer data from memory.
//
void Disk::memory_to_disk(unsigned zone, unsigned sector, unsigned addr, unsigned nwords)
{
    if (embedded_data) {
        throw std::runtime_error("Cannot write embedded image");
    } else if (volume_id == 0) {
        memory_to_file(zone, sector, addr, nwords);
    } else {
        memory_to_simh(zone, sector, addr, nwords);
    }
}

//
// Read tape/disk image in SIMH format: transfer data to memory.
//
void Disk::simh_to_memory(unsigned zone, unsigned sector, unsigned addr, unsigned nwords)
{
    unsigned req_zone = zone;
    zone += DISK_ZONE_OFFSET;
    if (zone >= num_zones)
        throw std::runtime_error(
            zone_bounds_message("disk", req_zone, num_zones - DISK_ZONE_OFFSET, path));

    unsigned offset_nwords = (DISK_ZONE_NWORDS * zone) + // start of the zone record
                             8 +                         // skip OS info
                             (256 * sector);             // sector offset

    unsigned offset_bytes = offset_nwords * sizeof(Word) + file_offset;
    if (lseek(file_descriptor, offset_bytes, SEEK_SET) < 0)
        throw std::runtime_error("Disk seek error");

    Word *destination = memory.get_ptr(addr);
    unsigned nbytes   = nwords * sizeof(Word);
    int nread         = read(file_descriptor, destination, nbytes);

    if (nread == 0) {
        // Read past the end of file - return zeroes.
        std::memset(destination, 0, nbytes);
    } else if (nread != (int)nbytes) {
        throw std::runtime_error("Disk read error");
    }

    // Drop the tag bits.
    std::transform(destination, destination + nwords, destination,
                   [](Word word) { return word & BITS48; });
}

//
// Write tape/disk image in SIMH format: transfer data from memory.
//
void Disk::memory_to_simh(unsigned zone, unsigned sector, unsigned addr, unsigned nwords)
{
    if (!write_permit)
        throw std::runtime_error("Cannot write to read-only disk");

    unsigned req_zone = zone;
    zone += DISK_ZONE_OFFSET;
    if (zone >= num_zones) {
        if (req_zone > MAX_ZONE)
            throw std::runtime_error(
                zone_bounds_message("disk", req_zone, num_zones - DISK_ZONE_OFFSET, path));

        // Extend the image, like Dispak does.
        off_t new_size = (off_t)(zone + 1) * DISK_ZONE_NWORDS * sizeof(Word) + file_offset;
        if (ftruncate(file_descriptor, new_size) < 0)
            throw std::runtime_error("Cannot extend " + path);
        num_zones = zone + 1;
    }

    unsigned offset_nwords = (DISK_ZONE_NWORDS * zone) + // start of the zone record
                             8 +                         // skip OS info
                             (256 * sector);             // sector offset

    unsigned offset_bytes = offset_nwords * sizeof(Word) + file_offset;
    if (lseek(file_descriptor, offset_bytes, SEEK_SET) < 0)
        throw std::runtime_error("Disk seek error");

    // Tag every word with instruction parity, which SIMH accepts both
    // as instruction and as operand.
    const Word *source = memory.get_ptr(addr);
    std::vector<Word> buf(nwords);
    std::transform(source, source + nwords, buf.begin(),
                   [](Word word) { return (word & BITS48) | PARITY_INSN; });
    ssize_t nbytes = nwords * sizeof(Word);
    if (write(file_descriptor, buf.data(), nbytes) != nbytes)
        throw std::runtime_error("Disk write error");
}

//
// Read binary file: transfer data to memory.
//
void Disk::file_to_memory(unsigned zone, unsigned sector, unsigned addr, unsigned nwords)
{
    if (zone >= num_zones)
        throw std::runtime_error(zone_bounds_message("file", zone, num_zones, path));

    unsigned offset_bytes = (4 * zone + sector) * PAGE_NBYTES / 4 + file_offset;
    if (lseek(file_descriptor, offset_bytes, SEEK_SET) < 0)
        throw std::runtime_error("File seek error");

    Word *destination = memory.get_ptr(addr);
    while (nwords-- > 0) {
        uint8_t buf[6];
        int nread = read(file_descriptor, buf, sizeof(buf));

        if (nread == 0) {
            // Read past the end of file - return zeroes.
            *destination++ = 0;
        } else if (nread != (int)sizeof(buf)) {
            throw std::runtime_error("File read error");
        } else {
            *destination++ = ((Word)buf[0] << 40) | ((Word)buf[1] << 32) | ((Word)buf[2] << 24) |
                             (buf[3] << 16) | (buf[4] << 8) | buf[5];
        }
    }
}

//
// Write binary file: transfer data from memory.
//
void Disk::memory_to_file(unsigned zone, unsigned sector, unsigned addr, unsigned nwords)
{
    if (!write_permit)
        throw std::runtime_error("Cannot write to read-only file");

    if (zone >= num_zones)
        throw std::runtime_error(zone_bounds_message("file", zone, num_zones, path));

    unsigned offset_bytes = (4 * zone + sector) * PAGE_NBYTES / 4 + file_offset;
    if (lseek(file_descriptor, offset_bytes, SEEK_SET) < 0)
        throw std::runtime_error("File seek error");

    const Word *source = memory.get_ptr(addr);
    while (nwords-- > 0) {
        const auto word      = *source++;
        const uint8_t buf[6] = {
            uint8_t(word >> 40), uint8_t(word >> 32), uint8_t(word >> 24),
            uint8_t(word >> 16), uint8_t(word >> 8),  uint8_t(word),
        };
        int nwrite = write(file_descriptor, buf, sizeof(buf));
        if (nwrite != (int)sizeof(buf)) {
            throw std::runtime_error("File write error");
        }
    }
}

//
// Read embedded data: transfer data to memory.
//
void Disk::embedded_to_memory(unsigned zone, unsigned sector, unsigned addr, unsigned nwords)
{
    if (zone >= num_zones)
        throw std::runtime_error(zone_bounds_message("embedded data", zone, num_zones));

    unsigned offset_bytes = (4 * zone + sector) * PAGE_NBYTES / 4;
    const uint8_t *ptr    = &embedded_data[offset_bytes];
    Word *destination     = memory.get_ptr(addr);

    while (nwords-- > 0) {
        *destination++ = ((Word)ptr[0] << 40) | ((Word)ptr[1] << 32) | ((Word)ptr[2] << 24) |
                         (ptr[3] << 16) | (ptr[4] << 8) | ptr[5];
        ptr += 6;
    }
}
