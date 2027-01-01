//
//  GraphTimestamp.swift
//  Nodal
//
//  Created by Devin Lehmacher on 5/12/24.
//

import Foundation
import AsyncAlgorithms

private struct GraphYearComponent {
    let year: Int

    init(yearString: String) throws {
        guard let year = Int(yearString), yearString.count == 4 else {
            throw NSError(domain: "GraphYearComponent", code: 1, userInfo: [NSLocalizedDescriptionKey: "Year must be a 4-digit integer"])
        }
        self.year = year
    }
}

private struct GraphMonthComponent {
    let month: Int

    init(monthString: String) throws {
        guard let month = Int(monthString), monthString.count == 2, month >= 1, month <= 12 else {
            throw NSError(domain: "GraphMonthComponent", code: 1, userInfo: [NSLocalizedDescriptionKey: "Month must be a 2-digit integer between 01 and 12"])
        }
        self.month = month
    }
}

private struct GraphDayComponent {
    let day: Int

    init(dayString: String) throws {
        guard let day = Int(dayString), dayString.count == 2, day >= 1, day <= 31 else {
            throw NSError(domain: "GraphDayComponent", code: 1, userInfo: [NSLocalizedDescriptionKey: "Day must be a 2-digit integer between 01 and 31"])
        }
        self.day = day
    }
}

private struct GraphTimeComponent {
    let time: Date

    init(timeString: String) throws {
        guard let parsedTime = parseTime(string: timeString) else {
            throw NSError(domain: "GraphTimeComponent", code: 1, userInfo: [NSLocalizedDescriptionKey: "Time string is not in the expected format"])
        }
        self.time = parsedTime
    }
}

func parseTime(string: String) -> Date? {
    let stringParts = string.split(separator: /\./)
    guard stringParts.count == 2 else {
        return nil
    }

    let nonFractional = stringParts[0]
    let fractionalSeconds = stringParts[1]

    let formatter = DateFormatter()
    formatter.dateFormat = "HH:mm:ss"
    formatter.timeZone = .gmt
    formatter.calendar = .utcISO8601
    guard let time = formatter.date(from: String(nonFractional)) else {
        return nil
    }

    guard let nanoseconds = Int(fractionalSeconds.padding(toLength: 9, withPad: "0", startingAt: 0).prefix(9)) else {
        return nil
    }
    let nanoInterval = TimeInterval(nanoseconds) / 1e9
    return time.addingTimeInterval(nanoInterval)
}

func makeDate(year: Int, month: Int, day: Int, time: Date) -> Date {
    var calendar = Calendar(identifier: .iso8601)
    calendar.timeZone = .gmt
    let timeComponents = calendar.dateComponents(
        [.hour, .minute, .second, .nanosecond],
        from: time
    )
    let dateComponents = DateComponents(
        calendar: calendar,
        timeZone: .gmt,
        year: year,
        month: month,
        day: day,
        hour: timeComponents.hour,
        minute: timeComponents.minute,
        second: timeComponents.second,
        nanosecond: timeComponents.nanosecond
    )
    assert(dateComponents.isValidDate)
    return dateComponents.date!
}

struct GraphTimestampBuilder {
    private var time: GraphTimeComponent?
    private var day: GraphDayComponent?
    private var month: GraphMonthComponent?
    private var year: GraphYearComponent?

    func parseTime(from string: String) -> GraphTimestampBuilder? {
        guard time == nil else {
            logWarn("tried to parse time twice")
            return nil
        }
        guard let timeComponent = try? GraphTimeComponent(timeString: string) else {
            return nil
        }
        var result = self
        result.time = timeComponent
        return result
    }

    func parseDay(from string: String) -> GraphTimestampBuilder? {
        guard day == nil else {
            logWarn("tried to parse day twice")
            return nil
        }
        guard let dayComponent = try? GraphDayComponent(dayString: string) else {
            return nil
        }
        var result = self
        result.day = dayComponent
        return result
    }

    func parseMonth(from string: String) -> GraphTimestampBuilder? {
        guard month == nil else {
            logWarn("tried to parse month twice")
            return nil
        }
        guard let monthComponent = try? GraphMonthComponent(monthString: string) else {
            return nil
        }
        var result = self
        result.month = monthComponent
        return result
    }

    func parseYear(from string: String) -> GraphTimestampBuilder? {
        guard year == nil else {
            logWarn("tried to parse year twice")
            return nil
        }
        guard let yearComponent = try? GraphYearComponent(yearString: string) else {
            return nil
        }
        var result = self
        result.year = yearComponent
        return result
    }

    func build() -> Date? {
        guard let year = year?.year,
          let month = month?.month,
          let day = day?.day,
          let time = time?.time else {
            return nil
        }
        return makeDate(year: year, month: month, day: day, time: time)
    }
}
